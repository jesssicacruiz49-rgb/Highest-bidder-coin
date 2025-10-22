(impl-trait .sip010-ft-trait.sip010-trait)

;; Highest Bidder Coin (HBC)
;; SIP-010 compatible fungible token with liquidity deposit, betting (commit-reveal), and auction bidding.

(define-constant ERR-NOT-AUTHORIZED u100)
(define-constant ERR-INSUFFICIENT-BALANCE u101)
(define-constant ERR-INVALID-AMOUNT u102)
(define-constant ERR-NOT-FOUND u103)
(define-constant ERR-NOT-OPEN u104)
(define-constant ERR-ALREADY-COMMITTED u105)
(define-constant ERR-NOT-REVEALABLE u106)
(define-constant ERR-ALREADY-REVEALED u107)
(define-constant ERR-AUCTION-ENDED u108)
(define-constant ERR-BID-TOO-LOW u109)
(define-constant ERR-NO-REFUND u110)

(define-data-var admin principal tx-sender)

;; SIP-010 token storage
(define-data-var total-supply uint u0)
(define-map balances { who: principal } { balance: uint })

(define-constant TOKEN-NAME (some "Highest Bidder Coin"))
(define-constant TOKEN-SYMBOL (some "HBC"))
(define-constant TOKEN-DECIMALS u6)

;; Liquidity vault and user shares
(define-data-var vault-total uint u0)
(define-map liquidity { who: principal } { amount: uint })

;; Betting (commit-reveal) storage
(define-constant MIN-REVEAL-DELAY u1)          ;; must reveal at least next block
(define-constant MAX-REVEAL-DELTA u144)        ;; ~24 minutes on Bitcoin 10s blocks on devnet
(define-map bet-commit { who: principal } { amount: uint, commit: (buff 32), height: uint, revealed: bool })

;; Odds tiers: maps a tier id to threshold out of 10_000 (i.e., basis points) and payout multiplier (e.g., 200 = 2.00x)
(define-map odds { tier: uint } { threshold: uint, payout-bps: uint })

;; Auctions
(define-map auctions { id: uint } { seller: principal, min-bid: uint, end: uint, highest-bidder: (optional principal), highest-bid: uint, open: bool })
(define-map escrow { id: uint, bidder: principal } { amount: uint })

;; ===== Utility =====
(define-read-only (is-admin (who principal))
  (ok (is-eq who (var-get admin))))

(define-public (set-admin (new principal))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err ERR-NOT-AUTHORIZED))
    (var-set admin new)
    (ok true)))

;; ===== SIP-010 =====
(define-read-only (get-name) (ok TOKEN-NAME))
(define-read-only (get-symbol) (ok TOKEN-SYMBOL))
(define-read-only (get-decimals) (ok TOKEN-DECIMALS))
(define-read-only (get-total-supply) (ok (var-get total-supply)))
(define-read-only (get-balance (who principal))
  (ok (default-to u0 (get balance (map-get? balances { who: who })))))

(define-private (mint (recipient principal) (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-eq tx-sender (var-get admin)) (err ERR-NOT-AUTHORIZED))
    (var-set total-supply (+ (var-get total-supply) amount))
    (map-set balances { who: recipient } { balance: (+ (default-to u0 (get balance (map-get? balances { who: recipient }))) amount) })
    (ok true)))

(define-public (mint! (recipient principal) (amount uint))
  (mint recipient amount))

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-eq sender tx-sender) (err ERR-NOT-AUTHORIZED))
    (let (
      (from-bal (default-to u0 (get balance (map-get? balances { who: sender }))))
      (to-bal (default-to u0 (get balance (map-get? balances { who: recipient }))))
    )
      (asserts! (>= from-bal amount) (err ERR-INSUFFICIENT-BALANCE))
      (map-set balances { who: sender } { balance: (- from-bal amount) })
      (map-set balances { who: recipient } { balance: (+ to-bal amount) })
      (ok true))))

(define-public (burn (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (let ((bal (default-to u0 (get balance (map-get? balances { who: tx-sender })))))
      (asserts! (>= bal amount) (err ERR-INSUFFICIENT-BALANCE))
      (map-set balances { who: tx-sender } { balance: (- bal amount) })
      (var-set total-supply (- (var-get total-supply) amount))
      (ok true))))

;; ===== Liquidity =====
(define-read-only (get-vault-total) (ok (var-get vault-total)))
(define-read-only (get-liquidity-of (who principal))
  (ok (default-to u0 (get amount (map-get? liquidity { who: who })))))

(define-private (debit (who principal) (amount uint))
  (let ((bal (default-to u0 (get balance (map-get? balances { who: who })))))
    (asserts! (>= bal amount) (err ERR-INSUFFICIENT-BALANCE))
    (map-set balances { who: who } { balance: (- bal amount) })
    (ok true)))

(define-private (credit (who principal) (amount uint))
  (let ((bal (default-to u0 (get balance (map-get? balances { who: who })))))
    ;; no-op assert to type the error branch as uint for try!
    (asserts! true (err ERR-INVALID-AMOUNT))
    (map-set balances { who: who } { balance: (+ bal amount) })
    (ok true)))

(define-public (deposit-liquidity (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    ;; Move tokens from user to contract vault
    (try! (debit tx-sender amount))
    (try! (credit (as-contract tx-sender) amount))
    ;; Credit liquidity shares
    (let ((prev (default-to u0 (get amount (map-get? liquidity { who: tx-sender }))))
         )
      (map-set liquidity { who: tx-sender } { amount: (+ prev amount) })
      (var-set vault-total (+ (var-get vault-total) amount))
      (ok true))))

(define-public (withdraw-liquidity (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (let ((liq (default-to u0 (get amount (map-get? liquidity { who: tx-sender }))))
         )
      (asserts! (>= liq amount) (err ERR-INSUFFICIENT-BALANCE))
      (map-set liquidity { who: tx-sender } { amount: (- liq amount) })
      (var-set vault-total (- (var-get vault-total) amount))
      (try! (debit (as-contract tx-sender) amount))
      (try! (credit tx-sender amount))
      (ok true))))

;; ===== Betting (commit-reveal) =====
(define-public (set-odds (tier uint) (threshold-bps uint) (payout-bps uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err ERR-NOT-AUTHORIZED))
    (asserts! (and (> threshold-bps u0) (<= threshold-bps u10000)) (err ERR-INVALID-AMOUNT))
    (asserts! (>= payout-bps u100) (err ERR-INVALID-AMOUNT))
    (map-set odds { tier: tier } { threshold: threshold-bps, payout-bps: payout-bps })
    (ok true)))

(define-read-only (get-odds (tier uint))
  (ok (map-get? odds { tier: tier })))

(define-public (commit-bet (amount uint) (tier uint) (commit (buff 32)))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-some (map-get? odds { tier: tier })) (err ERR-NOT-FOUND))
    (match (map-get? bet-commit { who: tx-sender })
      existing (err ERR-ALREADY-COMMITTED)
      (begin
        ;; lock funds in vault as part of bet
        (try! (debit tx-sender amount))
        (try! (credit (as-contract tx-sender) amount))
        (var-set vault-total (+ (var-get vault-total) amount))
        (map-set bet-commit { who: tx-sender } { amount: amount, commit: commit, height: block-height, revealed: false })
        (ok true)))))

(define-public (reveal-bet (salt (buff 32)))
  (let ((maybe (map-get? bet-commit { who: tx-sender })))
    (match maybe record
      (let (
            (amt (get amount record))
            (h (get height record))
            (revealed (get revealed record))
          )
        (begin
          (asserts! (is-eq revealed false) (err ERR-ALREADY-REVEALED))
          (asserts! (>= (- block-height h) MIN-REVEAL-DELAY) (err ERR-NOT-REVEALABLE))
          (asserts! (<= (- block-height h) MAX-REVEAL-DELTA) (err ERR-NOT-REVEALABLE))
          (asserts! (is-eq (get commit record) (sha256 salt)) (err ERR-NOT-REVEALABLE))
          (let ((od (unwrap! (map-get? odds { tier: u1 }) (err ERR-NOT-FOUND)))
                (threshold (get threshold od))
                (payout (get payout-bps od))
                (rand (mod (+ block-height h) u10000)))
            (map-set bet-commit { who: tx-sender } { amount: u0, commit: 0x0000000000000000000000000000000000000000000000000000000000000000, height: u0, revealed: true })
            (if (< rand threshold)
              (let ((win (/ (* amt payout) u100)))
                (asserts! (>= (var-get vault-total) win) (err ERR-INSUFFICIENT-BALANCE))
                (var-set vault-total (- (var-get vault-total) win))
                (try! (debit (as-contract tx-sender) win))
                (try! (credit tx-sender win))
                (ok { result: true, random: rand, payout: win }))
              (ok { result: false, random: rand, payout: u0 })))))
      (err ERR-NOT-FOUND))))

;; ===== Auctions =====
(define-public (start-auction (id uint) (min-bid uint) (end uint))
  (begin
    (asserts! (> min-bid u0) (err ERR-INVALID-AMOUNT))
    (asserts! (> end block-height) (err ERR-INVALID-AMOUNT))
    (match (map-get? auctions { id: id })
      existing (err ERR-INVALID-AMOUNT)
      (begin
        (map-set auctions { id: id } { seller: tx-sender, min-bid: min-bid, end: end, highest-bidder: none, highest-bid: u0, open: true })
        (ok true)))))

(define-public (bid (id uint) (amount uint))
  (let ((a (map-get? auctions { id: id })))
    (match a auction
      (if (not (get open auction))
          (err ERR-NOT-OPEN)
          (if (not (< block-height (get end auction)))
              (err ERR-AUCTION-ENDED)
              (let ((current (get highest-bid auction))
                    (min (get min-bid auction)))
                (if (not (> amount (if (> current min) current min)))
                    (err ERR-BID-TOO-LOW)
                    (begin
                      ;; move tokens into escrow
                      (try! (debit tx-sender amount))
                      (try! (credit (as-contract tx-sender) amount))
                      (var-set vault-total (+ (var-get vault-total) amount))
                      ;; refund previous highest (if any)
                      (match (get highest-bidder auction) prev
                        (begin
                          (map-set escrow { id: id, bidder: prev } { amount: current })
                          true)
                        true)
                      (map-set auctions { id: id } { seller: (get seller auction), min-bid: min, end: (get end auction), highest-bidder: (some tx-sender), highest-bid: amount, open: true })
                      (ok true))))))
      (err ERR-NOT-FOUND))))

(define-public (claim-refund (id uint))
  (let ((e (map-get? escrow { id: id, bidder: tx-sender })))
    (match e rec
      (let ((amt (get amount rec)))
        (map-delete escrow { id: id, bidder: tx-sender })
        (asserts! (>= (var-get vault-total) amt) (err ERR-INSUFFICIENT-BALANCE))
        (var-set vault-total (- (var-get vault-total) amt))
        (try! (debit (as-contract tx-sender) amt))
        (try! (credit tx-sender amt))
        (ok true))
      (err ERR-NO-REFUND))))

(define-public (settle-auction (id uint))
  (let ((a (map-get? auctions { id: id })))
    (match a auction
      (begin
        (asserts! (>= block-height (get end auction)) (err ERR-AUCTION-ENDED))
        (asserts! (get open auction) (err ERR-NOT-OPEN))
        (map-set auctions { id: id } { seller: (get seller auction), min-bid: (get min-bid auction), end: (get end auction), highest-bidder: (get highest-bidder auction), highest-bid: (get highest-bid auction), open: false })
        (match (get highest-bidder auction) hb
          (let ((winner hb)
                (amt (get highest-bid auction)))
            (asserts! (>= (var-get vault-total) amt) (err ERR-INSUFFICIENT-BALANCE))
            (var-set vault-total (- (var-get vault-total) amt))
            ;; pay seller
            (try! (debit (as-contract tx-sender) amt))
            (try! (credit (get seller auction) amt))
            (ok { winner: winner, amount: amt }))
          (ok { winner: tx-sender, amount: u0 })))
      (err ERR-NOT-FOUND))))

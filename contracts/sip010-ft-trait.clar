(define-trait sip010-trait
  (
    ;; SIP-010 trait interface minimal subset
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (optional (string-ascii 32)) uint))
    (get-symbol () (response (optional (string-ascii 32)) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
  )
)
import { Clarinet, Tx, Chain, Account, types, assertEquals } from "vitest-environment-clarinet";
import { describe, it, expect } from "vitest";

const CONTRACT = "highest-bidder-coin";

describe("Liquidity deposit/withdraw", () => {
  it("deposits increases vault and user liquidity; withdraw reverses", (ctx) => {
    const { chain, accounts } = ctx as { chain: Chain; accounts: Map<string, Account> };
    const deployer = accounts.get("deployer")!;
    const wallet1 = accounts.get("wallet_1")!;

    // mint tokens to wallet1
    let block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "mint!", [types.principal(wallet1.address), types.uint(1_000_000)], deployer.address),
    ]);
    expect(block.receipts[0].result).toEqual(types.ok(types.bool(true)));

    // initial balances
    const bUser0 = chain.callReadOnlyFn(CONTRACT, "get-balance", [types.principal(wallet1.address)], wallet1.address);
    expect(bUser0.result).toEqual(types.ok(types.uint(1_000_000)));

    // set odds tier so betting storage has defaults (not used here but ensures config ok)
    block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "set-odds", [types.uint(1), types.uint(5000), types.uint(200)], deployer.address),
    ]);
    expect(block.receipts[0].result).toEqual(types.ok(types.bool(true)));

    // deposit 100_000
    block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "deposit-liquidity", [types.uint(100_000)], wallet1.address),
    ]);
    expect(block.receipts[0].result).toEqual(types.ok(types.bool(true)));

    const v1 = chain.callReadOnlyFn(CONTRACT, "get-vault-total", [], wallet1.address);
    expect(v1.result).toEqual(types.ok(types.uint(100_000)));

    const l1 = chain.callReadOnlyFn(CONTRACT, "get-liquidity-of", [types.principal(wallet1.address)], wallet1.address);
    expect(l1.result).toEqual(types.ok(types.uint(100_000)));

    const bUser1 = chain.callReadOnlyFn(CONTRACT, "get-balance", [types.principal(wallet1.address)], wallet1.address);
    expect(bUser1.result).toEqual(types.ok(types.uint(900_000)));

    // withdraw 40_000
    block = chain.mineBlock([
      Tx.contractCall(CONTRACT, "withdraw-liquidity", [types.uint(40_000)], wallet1.address),
    ]);
    expect(block.receipts[0].result).toEqual(types.ok(types.bool(true)));

    const v2 = chain.callReadOnlyFn(CONTRACT, "get-vault-total", [], wallet1.address);
    expect(v2.result).toEqual(types.ok(types.uint(60_000)));

    const l2 = chain.callReadOnlyFn(CONTRACT, "get-liquidity-of", [types.principal(wallet1.address)], wallet1.address);
    expect(l2.result).toEqual(types.ok(types.uint(60_000)));

    const bUser2 = chain.callReadOnlyFn(CONTRACT, "get-balance", [types.principal(wallet1.address)], wallet1.address);
    expect(bUser2.result).toEqual(types.ok(types.uint(940_000)));
  });
});

# TinySol: reference semantics

This document fixes the semantics that the Lean formalization of TinySol will
define, and that proofs about TinySol contracts will rely on. It is written
incrementally, and each section states its status: *decided*, or *draft* (the
direction is decided, the details need further iterations before encoding them
in Lean). The questions still open are collected at the end.

The guiding requirement is:

> **The semantics must not under-approximate the behaviours of the EVM**, except
> for the discrepancies documented in the [README](../README.md#differences-from-solidity).
> Every outcome that a TinySol contract can have when compiled with solc and run
> on the EVM must be an outcome allowed by the semantics.

The semantics may *over*-approximate: it may allow outcomes that the EVM never
shows. This is sound for safety properties, i.e. statements about all the
outcomes of a transaction, such as invariants. The price is that a property
that only holds thanks to the behaviours removed by the over-approximation cannot
be proved.

The semantics is therefore a *relation*, which may be nondeterministic. The
OCaml interpreter (`lib/main.ml`) is a deterministic function that picks one
of the allowed outcomes: it is one *resolution* of the nondeterminism. Hence:

- every execution of the interpreter is an execution of the semantics;
- a conformance test passes when the outcome observed in the EVM (Forge) is
  one of the outcomes allowed by the semantics. It need not be the one the
  interpreter picks.

## 1. Gas

*Status: decided.*

### 1.1 What is abstracted

TinySol does not count gas. In the EVM, gas affects an execution only by making
it run out of gas: the current call frame fails, and all its effects (storage,
balances, nested calls) are rolled back. The gas limit of a transaction is
chosen by whoever sends it. The amount of gas a call gets depends on:

- the gas the caller has left;
- the 63/64 rule: a call gets at most 63/64 of the caller's remaining gas;
- the 2300 gas stipend of `transfer`;
- the call depth limit of 1024 (a call beyond it fails).

None of these is counted. They are all covered by a single principle.

### 1.2 Principle: any call frame may run out of gas at any point

> At any step, the execution of a call frame may fail with *out of gas*.
> Its effects are discarded, and its caller observes a failure, exactly as if
> the frame had reverted.

What the caller observes depends on how the frame was entered:

| Frame entered by | Failure of the frame |
|---|---|
| a transaction | the transaction reverts: the state is unchanged |
| a low-level call `(b, ) = a.call{...}(...)` | the call returns `false`, the state is rolled back to the one before the call, and the caller continues |
| a high-level call `I(a).f(...)`, `this.f(...)` | the caller reverts (and so on, up the call stack) |
| `transfer` (`receive()`/`fallback()` of the recipient) | the caller reverts (and so on, up the call stack) |

### 1.3 Simplified rules

Because a failing frame leaves no effects, the step at which it fails does not
matter: all the failure points of a frame have the same outcome. A failure in a
high-level call or in a `transfer` propagates to the caller. So it ends at the
nearest enclosing frame whose failure is caught, i.e. a low-level call or the
transaction, with the same outcome as if *that* frame had failed. Hence the
principle of 1.2 is equivalent to two rules, each a binary choice:

- **(OOG-Tx)** a transaction may revert, leaving the state unchanged;
- **(OOG-Call)** a low-level call may return `false`, leaving the state as it was
  before the call (without executing the callee at all).

In all other respects, the semantics is the deterministic one of the
interpreter. In a proof, each low-level call contributes one case split. Its
failure branch is usually trivial, and for invariants the failure branch of a
transaction is trivial.

The Lean development should:

1. define the semantics with the principle of 1.2, one failure point per step,
   as the reference;
2. prove that it has the same outcomes as the semantics with (OOG-Tx) and
   (OOG-Call);
3. state the properties of contracts with respect to the latter.

Remarks:

- (OOG-Call) also covers the calls to accounts without code. In the EVM these
  cannot run out of gas once the caller has paid for the call, so here the
  semantics over-approximates. This is harmless.
- (OOG-Call) is not an artifact of the abstraction: whoever sends a transaction
  can choose its gas limit so that a low-level call runs out of gas, while its
  caller continues with the remaining 1/64 ("insufficient gas griefing"). A
  property that ignores this branch would not hold in the EVM.
- A diverging execution (TinySol has no loops, so it can only diverge through
  unbounded recursion or reentrancy) has no outcome of its own. In the EVM it runs
  out of gas, and that outcome is given by the failure branches above.

### 1.4 Deterministic failures within the stipend

Within a `receive()`/`fallback()` executed by `transfer`, and in the functions it
calls, some operations always exceed the 2300 gas stipend in the EVM:

- storage writes;
- sending ETH (a value transfer costs at least 9000 gas);
- `selfdestruct` (at least 5000 gas).

These operations revert, deterministically, in both the semantics and the
interpreter (`check_sstore` and `check_value_transfer` in
`lib/sysstate.ml`, and the `SelfDestruct` rule in `lib/main.ml`). This only removes branches in which the EVM always fails,
so it does not under-approximate.

The failures that depend on the exact cost (e.g. two cold storage reads) are
left to the principle of 1.2.

### 1.5 The interpreter as a resolution

The interpreter never takes a failure branch of 1.2 or 1.3. A transaction or a
low-level call fails only when its execution reverts, including the
deterministic failures of 1.4. It has no step bound. A diverging transaction
makes the interpreter loop, and tools that need termination bound the number of
steps explicitly (`exec_cmd_bounded`, `exec_tx_with`): reaching the bound is
reported as inconclusive, not as a revert.

Consequently, the known divergences of the Forge conformance tests due to gas,
listed in [scripts/known_divergences.txt](../scripts/known_divergences.txt), are not
divergences from the semantics. In those tests the EVM takes a failure branch
that the semantics allows and the interpreter does not take.

## 2. ETH received without executing code

*Status: draft.*

### 2.1 What happens in the EVM

In the EVM, the balance of an account can increase without any of its code being
executed (no `receive()`, `fallback()` or payable function runs):

1. the account is the beneficiary of a `SELFDESTRUCT`. Since EIP-6780 (Cancun),
   the contract is not always deleted, but its ETH is always sent;
2. the account is the fee recipient of a block (priority fees);
3. the account receives a withdrawal from the beacon chain (EIP-4895, Shanghai);
4. ETH is sent to an address before a contract is deployed there. The address of
   a contract can be computed in advance, both with `CREATE` (from the sender and
   its nonce) and with `CREATE2`. So the contract starts with a positive balance,
   which its constructor can observe.

None of this can be prevented by the receiving contract. Cases 2 and 3 happen
outside transactions: fees are credited after the transaction, and withdrawals
at the end of the block. Case 4 is a transaction that precedes the deployment.
So, *within* a transaction, case 1 is the only one: some code executes
`SELFDESTRUCT`.

### 2.2 Rules

- **(Force)** *Between two transactions*, the balance of any account may increase
  by any amount `n > 0`. No code is executed, and nothing else changes. If the
  account does not exist, it is created without code and with balance `n`. This
  covers cases 2, 3 and 4.
- **`selfdestruct(e)`** is a command of TinySol, with the semantics of Cancun. It
  covers case 1:
  - the whole balance of the current contract is added to the balance of `e`,
    without executing the code of `e`; if `e` does not exist, it is created
    without code;
  - the current call frame ends, as with `return`, but with no returned values.
    A high-level caller that expects return values then reverts: solc checks the
    size of the returned data, also when the results of the call are discarded.
    A low-level call succeeds, and a transaction succeeds;
  - the contract is *not* deleted, and if `e` is the contract itself, nothing
    changes except that the frame ends. In the EVM, a contract is deleted (and,
    if `e` is itself, its ETH is burnt) only when it self-destructs in the
    transaction that created it. In TinySol a contract is created by a deploy
    transaction, and contracts cannot create contracts, so this can only happen in
    the constructor, where `selfdestruct` is rejected by the typechecker;
  - it is not allowed in `view`/`pure` functions. Within the 2300 stipend it
    always reverts, because it costs at least 5000 gas. This is one more
    deterministic failure in the sense of 1.4.

Within a transaction there is no (Force) rule: balances change only through the
code that is executed. This keeps reasoning about a transaction operational.
For example, `address(this).balance` cannot change between two reads in the same
frame with no call in between, just as in the EVM.

**Deployment.** A contract may be deployed at an address that already holds an
account without code. The contract keeps the balance of that account, so in
the constructor `address(this).balance` can be larger than `msg.value`.

### 2.3 Soundness depends on the environment

The rules of 2.2 do not under-approximate the EVM only if the contracts that can
execute during a transaction are able to perform every `SELFDESTRUCT` that EVM
code could perform. This holds if the environment of the verified contracts is
modelled adequately; see section 3.

### 2.4 Bound on the total supply

(Force) lets balances grow without limit. Balances are `uint256`, so an
expression such as `a.balance + b.balance` could overflow in the semantics,
which never happens in the EVM: the total supply of ETH is about 1.2 * 10^26 wei,
i.e. less than 2^87. Properties of the form "this function does not revert"
would then fail on spurious overflows.

Proposal: the semantics carries the invariant that the sum of all the balances
is at most a fixed constant `S`, much smaller than 2^256 (e.g. `S = 2^128`). A
(Force) step is allowed only if it preserves the invariant. Transactions, calls
and `selfdestruct` move ETH between accounts, so they preserve the sum.

### 2.5 The interpreter

The interpreter implements `selfdestruct` and deployment at an address that
already holds ETH, as in 2.2 (`SelfDestruct` in `step_cmd`, and `exec_tx_with`
in `lib/main.ml`). It never takes a (Force) step on its own. Two tools perform
steps that are instances of (Force):

- the `faucet` command of the CLI (`faucet` in `lib/main.ml`), between transactions;
- the `vm.deal` cheatcode of the Forge test runner, between the statements of a
  test. `vm.deal` *sets* the balance, so it can also decrease it. That is a
  cheatcode of the tests, not part of the semantics.

Regression tests: `regression/SelfDestruct.t.sol` (Forge and tinysol), the
`sd_*` cases in `regression/typecheck`, and `test_deploy_prefunded` in
`test/semantics.ml`.

### 2.6 Consequences for properties

- *Invariants* must hold under (Force) and `selfdestruct` as well. For Bank,
  `balance(Bank) == sum of the credits` does not: it fails after ETH arrives at
  Bank in either way. What does hold is `balance(Bank) >= sum of the credits`.
- *"Someone can ..." properties.* "If Bank has a positive balance, then someone can
  withdraw it" is false: the ETH that arrives without executing Bank's code is not
  credited to anybody, so nobody can ever withdraw it. A version that can be
  proved is stated in terms of the credits: "if `credits[u] > 0`, then `u` can
  withdraw `credits[u]`".

## 3. The environment of the verified contracts

*Status: draft.*

### 3.1 The problem

The contracts that interact with a verified contract (e.g. an attacker calling
Bank, or receiving its ETH) are arbitrary EVM code, not only TinySol code: they
can use loops, `SELFDESTRUCT`, `delegatecall`, inspect the remaining gas, and so
on. If properties only quantify over environments made of TinySol contracts, they
may miss attacks.

### 3.2 Assumption: TinySol environments are expressive enough

> **(Env)** For every EVM execution involving the verified contracts, there is an
> environment of TinySol contracts that has the same effects on the verified
> contracts.

Justification. What other code can do to a verified contract is:

- call its functions, with any arguments and value, including reentrant calls;
- return values to it, or revert;
- send it ETH, also by `selfdestruct`;
- run out of gas, which is covered by section 1.

A single EVM execution is finite and deterministic, so the behaviour of the
other code in that execution can be hard-coded in a TinySol contract without
loops. A storage counter and a chain of `if`s are enough to behave differently
at each (reentrant) invocation. Loops, `delegatecall`, `staticcall` and
inspecting the gas only affect the other code's own state or what it observes,
not the verified contract.

(Env) is a meta-level assumption: there is no EVM model in Lean, so it cannot be
proved there. It inherits the differences documented in the README (e.g. on the
ABI encoding of arguments).

### 3.3 The most general attacker

Proving properties "for every environment of TinySol contracts" requires
reasoning about arbitrary code, which is hard. The plan for Lean:

1. define a *most general attacker*: an account whose frames may, at any point,
   call any function of any contract with any arguments and value (within its
   balance), return any values, revert, or `selfdestruct`;
2. prove in Lean that every environment of TinySol contracts behaves like a special
   case of the most general attacker (this can be proved, since both are
   defined in Lean);
3. state and prove the properties of contracts against the most general attacker.

With this approach, `selfdestruct` in TinySol serves to express concrete attacks
and test them against the EVM. The proofs rest on the most general attacker.

## Open questions

1. **Total supply** (2.4). Is a bound on the sum of the balances acceptable? With
   which constant?
2. **Who controls each choice.** For "someone can ..." properties, each
   nondeterministic choice should be labelled with who controls it:
   - the sender of the transaction, through the gas limit: (OOG-Tx), (OOG-Call);
   - nobody, because it depends on the actual cost: running out of gas within
     the 2300 stipend;
   - the environment: (Force), the most general attacker, and the transactions of
     other users interleaved with the witness (front-running).

   A "someone can ..." property is then proved by a witness that takes none of
   the sender's failure branches and avoids the stipend. To carry the witness
   over to the EVM, this needs an assumption: *every such execution can happen in
   the EVM with a large enough gas limit.* That assumption has its own limits,
   which must be documented: the block gas limit, and the call depth limit (with
   the 63/64 rule, the gas needed grows with the depth of nested calls).
3. **The most general attacker** (3.3). Its precise definition: which accounts it
   controls, how much ETH it holds, and how its frames interleave with the
   verified contracts.

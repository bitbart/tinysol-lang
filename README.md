# tinysol-lang

An OCaml interpreter and typechecker for a tiny fragment of Solidity

## Installation

Install [opam](https://opam.ocaml.org/doc/Install.html), the OCaml official package manager. Assuming you're working on Ubuntu:
```bash
sudo apt install opam
```
Then, you must initialize opam. This installs OCaml and creates a default switch:
```bash
opam init --bare -a -y
```
Here we assume you will work on the default switch. To check that a switch actually exists:
```bash
opam switch list
```
In case the previous command shows an empty list, you must manually create a switch:
```bash
opam switch create tinysol ocaml-base-compiler
```
This creates a switch with the most up-to-date version of the OCaml compiler.

The following command updates environment variables, to make OCaml commands available on the current switch:
```bash
eval $(opam env)
```

Finally, install the OCaml packages:
```bash
opam install -y dune ocaml-lsp-server odoc ocamlformat utop menhir ppx_inline_test
```
In particular, this installation includes:
- [**dune**](https://dune.readthedocs.io/), a build system for OCaml projects, similar to make;
- [**utop**](https://opam.ocaml.org/blog/about-utop/), a REPL interface for OCaml;
- [**Menhir**](http://gallium.inria.fr/~fpottier/menhir/), a parser generator;
- [**ppx_inline_test**](https://github.com/janestreet/ppx_inline_test), a tool for writing in-line tests in OCaml.

## Usage

To build the project, run:
```bash
dune build
```

To run unit tests:
```bash
dune test
```

## Differences from Solidity

TinySol covers a fragment of Solidity. Within this fragment, its semantics and its typechecker
are meant to coincide with those of Solidity, with the deliberate differences and restrictions
listed below. This claim is checked by the regression tests (see [Testing](#testing-contracts-with-forge)):
the tests that diverge because of these differences are listed in
[scripts/known_divergences.txt](scripts/known_divergences.txt) (semantics) and marked in
[regression/typecheck](regression/typecheck) (typechecker).

### Gas

TinySol does not count gas. The semantics (see [docs/semantics.md](docs/semantics.md#1-gas)) is
nondeterministic about it: any call frame may run out of gas at any point. This makes it
over-approximate the EVM: every outcome the EVM can produce is allowed. Since a frame that runs
out of gas leaves no effects, this amounts to two rules:
- a transaction may revert, leaving the state unchanged;
- a low-level call may return `false`, leaving the state as it was before the call.

The interpreter is one deterministic resolution of these choices: it never runs out of gas.
In detail:

- `transfer` executes the `receive()` of the recipient contract (or its `fallback()`, if it has no
  `receive()`), which in the EVM only gets 2300 gas. TinySol reverts on the operations that
  always exceed it (storage writes, sending ETH), also in the functions called from there, and
  allows everything else. Other operations may still exceed 2300 gas (e.g., two storage reads, or
  a call to a contract not yet accessed in the transaction). The semantics covers this by letting
  such a function run out of gas at any point, which makes the `transfer` revert. The interpreter
  never takes this choice, while the EVM does when the actual cost exceeds 2300 gas.
- Low-level calls forward all the gas, as in Solidity. The interpreter does not model the option
  `{gas: n}` (not supported), the 63/64 rule, or the call depth limit (1024). In the EVM they can
  make a low-level call fail while its caller continues: e.g., the sender of a transaction can choose
  the gas limit so that the callee runs out of gas, and the caller continues with the remaining
  1/64. The semantics covers this, since any low-level call may return `false`. A property that
  relies on a low-level call succeeding cannot be proved.
- The semantics has no bound on the number of steps, i.e. gas is unbounded. Since TinySol has no
  loops, an execution can only diverge through calls (e.g., infinite recursion or reentrancy); a
  diverging transaction has no outcome of its own. In the EVM it runs out of gas and reverts, which
  is an outcome allowed by the semantics (a transaction may revert). Hence gas
  never makes TinySol reject an execution that succeeds in the EVM: as far as gas is concerned,
  properties of the form "if a transaction succeeds, then ..." carry over to the EVM (the other
  differences listed here must be considered separately).
- Transaction fees are not modelled (a known discrepancy). In the EVM, the sender of a transaction
  pays a fee (gas used × gas price) even when the transaction reverts, and the fee recipient of
  the block receives part of it. In TinySol, a transaction changes the balances only through the ETH
  it transfers. Hence, the ETH balances of TinySol are those of the EVM net of transaction fees, and
  properties about balances must be read accordingly. For example, "the ETH balance of A decreases
  only in a `deposit` sent by A" may hold in TinySol, while in the EVM any transaction sent by A
  decreases its balance, including a `withdraw` of an amount smaller than the fee, and a reverted one.
- The test runner (`tinysol test`) stops each statement of a test after 100,000 steps, reporting
  the test as failed with the message `step limit reached (inconclusive ...)`, not as a revert.

### Low-level calls and fallback

Supported, with the same semantics as in Solidity:
- `(bool b, ) = e.call{value: v}(abi.encodeWithSignature("f(uint256,bool)", e1, e2));`, also in the
  forms `(b, ) = ...` and with `""` as calldata;
- dispatch: the calldata selects the public/external function whose signature, written with the
  canonical ABI types (`uint256`, `int256`, `bool`, `address`; `uint8` for enums, `address` for
  contract types), is *literally* equal to the given one (e.g., `"f(uint)"` does not select
  `f(uint256)`); if there is none, `fallback()` is executed; with empty calldata, `receive()` is
  executed, or `fallback()` if there is no `receive()`; if no function is selected, the call fails;
- sending ETH to a non-payable function, or more ETH than the balance of the caller, makes the call fail;
- a failed call does not revert the caller: the state is rolled back to the one before the call,
  and the call returns `false`. In the interpreter, calls to accounts without code always succeed
  (the semantics also allows any low-level call to fail by running out of gas: see [Gas](#gas));
- `fallback() external [payable]`, without parameters and return values. `fallback()` is also
  executed by `transfer` (see above), by transactions calling a function that does not exist, and
  by high-level calls (e.g., `I(a).f()`) to a contract without the called function, when the
  result of the call is not used.

Not supported, or different:
- the returned data (`(bool b, bytes memory data) = ...`: TinySol has no `bytes`); a low-level
  call can only occur as the right-hand side of `(b, ) = ...`, not as a statement on its own or
  within an expression;
- calldata other than `""` and `abi.encodeWithSignature(...)` (e.g., `abi.encodeWithSelector`,
  `abi.encodeCall`, raw bytes), `msg.data`, and `fallback(bytes calldata) returns (bytes memory)`;
- `staticcall`, `delegatecall`, and `send`;
- arguments: Solidity ABI-encodes the arguments regardless of the signature, and the callee decodes
  them; TinySol passes the argument values directly. Hence, a call fails when the number of
  arguments differs from that of the parameters (Solidity ignores additional arguments), or when
  a value does not fit the type of the parameter (Solidity reinterprets the encoding: e.g., a
  negative `int` passed to a `uint` parameter becomes a large `uint`);
- `call` and `fallback` are keywords, so they cannot be used as identifiers.

### Selfdestruct

`selfdestruct(e);` is supported, with the semantics of the EVM since Cancun (EIP-6780):
- the whole balance of the contract is sent to `e` (an `address payable`), without executing
  the code of `e` (so the ETH is received also by contracts without `receive()`/`fallback()`, or
  whose `receive()` reverts);
- the call frame ends, with no returned values. Hence, a high-level call to a function that
  declares return values reverts if the function self-destructs (also when its results are
  discarded), as in Solidity, while a low-level call succeeds;
- the contract is not deleted: its code and storage are kept, and it can still be called. If
  `e` is the contract itself, its balance does not change;
- `selfdestruct` cannot occur in `view`/`pure` functions, and it reverts within a `receive()`
  executed by `transfer` (it costs at least 5000 gas: see [Gas](#gas)).

Not supported, or different:
- `selfdestruct` in the constructor (rejected by the typechecker). In the EVM, a contract that
  self-destructs in the transaction that creates it is deleted, while TinySol never deletes
  contracts. Outside the constructor this cannot happen, since TinySol contracts cannot create
  contracts;
- Forge tests: a contract created in a test function and self-destructing in the same test
  function is deleted by the EVM, since they are the same transaction (in particular, its ETH is
  burnt if `e` is the contract itself). Deploy the contracts that self-destruct in `setUp()`,
  which Forge executes in a separate transaction;
- solc ≥ 0.8.18 warns that `selfdestruct` is deprecated.

`selfdestruct` is the only way, within a transaction, in which a contract can receive ETH without
executing its code. Between transactions, ETH can also arrive from outside (e.g., block rewards):
see [docs/semantics.md](docs/semantics.md#2-eth-received-without-executing-code). A contract can be
deployed at an address that already holds ETH: it keeps that balance.

### Modifiers

Supported, with the same semantics as in Solidity:
- `modifier m(T1 x1, ...) { ... _; ... }`, also without parameters (`modifier m { ... }`);
- invocations in the headers of functions, constructors, `receive()` and `fallback()`, in any order
  w.r.t. visibility and mutability (e.g., `function f(uint v) public onlyOwner atLeast(v, 3) { ... }`),
  with or without `()` when there are no arguments; modifiers are applied from left to right, and
  the arguments of a modifier are evaluated when the modifier is entered;
- any number of `_`, also within conditionals (e.g., `if (c) { _; }`: when the body is not executed,
  the function returns the default values).

Modifiers are expanded at parse time (the typechecker and the interpreter only see ordinary
functions): the function body is inlined in place of `_`, and the parameters of the modifier become
local variables, renamed to avoid clashes. Since inlining differs from the Solidity semantics in two
cases, TinySol rejects them:
- `return` in a function whose modifier has code after `_` (in Solidity, `return` only exits the
  function body, and the rest of the modifier is still executed), or that has more than one `_`;
- a function parameter with the same name as a (state) variable used by one of its modifiers.

Not supported: `virtual`/`override` modifiers (TinySol has no inheritance). `_` is a keyword.

### Multiple return values

Supported, with the same semantics as in Solidity:
- functions with multiple return values: `function f() public view returns (int, bool) { return (x, b); }`;
  a function that terminates without `return` returns the default values of its return types;
- destructuring assignments `(y, z) = e.f(...);` (to local or state variables) and declarations
  `(int y, bool z) = e.f(...);`, possibly with empty components (e.g., `(, bool z) = e.f();`);
- `return e.f(...);`, where `f` returns multiple values.

Not supported, or different:
- tuple expressions other than function calls (e.g., `(x, y) = (y, x);`), and nested tuples;
- assigning the same variable more than once in a destructuring assignment (e.g., `(y, y) = e.f();`)
  is rejected by the typechecker (Solidity accepts it);
- in Forge tests, the test contract cannot destructure the values returned by a call.

### Typechecking of function calls

As in Solidity, the typechecker checks that:
- the called function is declared in the contract type of the callee (`this` has the type of the
  current contract), and it is `public` or `external`; functions cannot be called on addresses,
  and `receive()`/`fallback()` cannot be called by name;
- the number and the types of the arguments match those of the parameters;
- ETH (`{value: v}`) is only sent to `payable` functions;
- a call in an expression returns exactly one value, of the expected type; the number and the types
  of the values in a destructuring assignment match those returned by the function;
- the mutability of the caller (`view`/`pure`) is compatible with that of the callee;
- `address(c)` is allowed for contracts, while `payable(c)` requires that the contract `c` can
  receive ETH (it has a `receive()` or a payable `fallback()`), and a non-payable address cannot be
  converted to such a contract (`C(payable(a))` is needed).

`tinysol typecheck <file>` typechecks each contract in the file, and uses the other contracts in
the same file to typecheck calls to their functions: a call to a contract that is not in the file
is an error (as in Solidity, where it would need an `import`, which `tinysol typecheck` does not
follow).

### Other differences

- the only integer types are `uint` and `int`, i.e. `uint256` and `int256` (smaller types such as
  `uint8` are not supported). Their semantics is that of Solidity (represented with arbitrary-precision
  integers): arithmetic is checked (an operation reverts when its result does not fit in its type),
  division rounds towards zero, and conversions between `int` and `uint` reinterpret the two's
  complement representation (e.g., `uint(int(-1))` is 2^256 - 1). Literal expressions are evaluated
  with arbitrary precision, and a literal is convertible to `uint`/`int` only if it fits;
- initializers of state variables (including `constant` and `immutable` ones) must be nonnegative
  literals: Solidity also admits expressions (e.g., `int constant M = N + 1;`). As in Solidity, `constant`
  variables must be initialized and can never be assigned, while `immutable` variables can only
  be assigned in the constructor (possibly more than once, even when initialized, as in solc ≥ 0.8.21);
- `skip`, `value`, `balance`, `transfer`, `selfdestruct`, `call`, `fallback`, `receive`, `modifier`, `_`, and the
  keywords of the legacy test format (`faucet`, `deploy`, `assert`, `lastReverted`) are keywords,
  so they cannot be used as identifiers;
- not supported: internal function calls (`f()`: TinySol only has external calls `this.f()`),
  tuple expressions (`(x, y) = (y, x)`), arrays, structs, strings, `bytes`, events, inheritance,
  loops, `delete`, `revert`, `assert`, and `emit`.

## Testing contracts with Forge

Contract tests are written as [Forge](https://getfoundry.sh/) tests (`*.t.sol`), and they are run
both by Forge (i.e., by the actual Solidity compiler and the EVM) and by tinysol.
This way, the same test checks that tinysol is coherent with Solidity.

### Setup

Install [Foundry](https://getfoundry.sh/introduction/installation/), and fetch
[forge-std](https://github.com/foundry-rs/forge-std) (the repository root is a Foundry project,
see [foundry.toml](foundry.toml)):
```bash
git submodule update --init
```
Forge dependencies live in `deps/` (instead of the usual `lib/`, which contains the OCaml sources).

### Organization of the tests

- [contracts](contracts): sample contracts (Crowdfund, Escrow, EtherStore, EtherStoreCall, PriceBet,
  SimpleTransfer, Vault), each with its Forge test (`*.t.sol`). The versions of Bank are in
  [contracts/bank/versions](contracts/bank/versions): `Bank_call` (withdraw with a low-level call),
  `Bank_transfer` (withdraw with `transfer`), and `Bank_call_noreq` (as `Bank_call`, but ignoring
  the result of the call);
- [regression](regression): regression tests of the features of tinysol, and of the bugs fixed along the way:
  - expressions and types: `Arithmetic` (checked arithmetic, conversions), `Division`, `Types`
    (default values, mappings with all key/value types, getters, enums), `Constants`, `Conditionals`
    (also short-circuit and conditional expressions), `Mappings`, `Scoping`;
  - calls and transfers: `FunctionCalls`, `MultipleReturns`, `Environment` (`msg.sender`, `msg.value`,
    balances, `block.number`, rollback of nested effects), `Transfer`, `LowLevelCall`, `Modifiers`;
- [regression/typecheck](regression/typecheck): typechecking tests, i.e. small contracts that must be
  accepted or rejected both by solc and by the tinysol typechecker (see
  [Typechecking conformance](#typechecking-conformance)).

### Writing a test

Consider the sample [Bank](contracts/bank/versions/Bank_call.sol) contract:
```solidity
//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract Bank {
    mapping (address user => uint credit) credits;

    function deposit() public payable {
        credits[msg.sender] += msg.value;
    }

    function withdraw(uint amount) public {
        require(amount > 0);
        require(amount <= credits[msg.sender]);

        credits[msg.sender] -= amount;

        (bool success,) = msg.sender.call{value: amount}("");
        require(success);
    }
}
```
A test for this contract is [Bank_call.t.sol](contracts/bank/versions/Bank_call.t.sol) (excerpt):
```solidity
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank_call.sol";

contract BankTest is Test {
    Bank bank;
    address a = makeAddr("a");
    address b = makeAddr("b");

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(b, 100);
        vm.prank(a);
        bank = new Bank();
    }

    function test_withdraw() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        vm.prank(b);
        bank.deposit{value: 30}();

        // cannot withdraw more than the credit
        vm.prank(a);
        vm.expectRevert();
        bank.withdraw(21);

        vm.prank(a);
        bank.withdraw(15);
        assertEq(a.balance, 95);
        assertEq(b.balance, 70);
        assertEq(address(bank).balance, 35);
    }
}
```

### Running tests

To run the tests with tinysol:
```bash
dune exec tinysol test contracts/bank/versions/Bank_call.t.sol
```
```
Ran 12 tests for contracts/bank/versions/Bank_call.t.sol:BankTest
[PASS] test_assets_dec_onlyif_deposit_violated()
...
[PASS] test_withdraw_zero()
Suite result: ok. 12 passed; 0 failed
```
To run them with Solidity:
```bash
forge test
```
To run all the tests (`contracts/**/*.t.sol` and `regression/**/*.t.sol`) on both sides, and compare the outcome of each test:
```bash
scripts/conformance.sh                       # add -v to see failure reasons
scripts/conformance.sh regression            # only the tests in a directory (or in given .t.sol files)
```
```
TEST                                                         FORGE    TINYSOL  VERDICT
contracts/bank/versions/Bank_call.t.sol:BankTest::test_deposit PASS     PASS     ok
...
198 ok, 0 mismatches, 0 failing on both sides, 4 known divergences
```
A `MISMATCH` means that tinysol and Solidity disagree on that test.
The script exits with a non-zero status unless every test passes on both sides.

### Which Forge tests can tinysol run?

tinysol runs a subset of Forge tests. Each test file must contain one test contract (a contract
that inherits from `Test`); for each function `test*`, tinysol deploys the test contract,
evaluates its state variable initializers, runs `setUp()` (if present), and then runs the test.
Contracts are found through the `import` directives of the test file (relative paths are
resolved w.r.t. the importing file, the other ones w.r.t. the repository root), or in the test file itself.

The supported statements in the test contract are:

| Statement | Notes |
|---|---|
| `T x;`, `T x = rhs;`, `x = rhs;`, `x += e;`, `x -= e;` | `rhs` is an expression or `new C{value: v}(args)`; `T` is a base type or a contract name |
| `e.f{value: v}(args);`, `new C{value: v}(args);` | `e` is `x`, `C(e)`, `address(e)`, `payable(e)` or `this`; in `e.f`, the option `gas: g` is accepted and ignored (the interpreter never runs out of gas) |
| `payable(e).transfer(amt);` | |
| `assertEq`, `assertNotEq`, `assertTrue`, `assertFalse`, `assertGt`, `assertGe`, `assertLt`, `assertLe`, `assert` | with an optional message |
| `vm.prank(a)`, `vm.startPrank(a)`, `vm.stopPrank()` | |
| `vm.expectRevert()` | without arguments: revert reasons are not compared |
| `vm.deal(a, n)`, `deal(a, n)`, `hoax(a, n)`, `startHoax(a, n)`, `vm.roll(n)`, `vm.label(...)` | |
| `f(args);` | call to another (helper) function of the test contract |

Expressions are those of tinysol, plus `makeAddr("name")` and address literals `address(0x...)`.
Public state variables of the tested contracts have getters (`bank.credits(a)`), as in Solidity.

Limitations:
- no control flow (`if`, loops) in test functions, no fuzz tests (test functions with parameters);
- after `vm.prank` or `vm.expectRevert`, the next statement must perform at most one call;
- the test contract cannot receive ETH through `receive()`;
- addresses computed by `new` and `makeAddr` differ from those of Forge, so tests should not depend
  on concrete address values;
- avoid addresses `0x1`–`0x11` (EVM precompiles): use `makeAddr`;
- contracts that self-destruct should be deployed in `setUp()` (see [Selfdestruct](#selfdestruct));
- low-level calls cannot be performed by the test contract (they can be performed by the tested contracts),
  nor can it destructure multiple return values;
- see also [Differences from Solidity](#differences-from-solidity).

### Known divergences

Tests whose outcome is expected to differ, because tinysol deliberately abstracts some aspects of
the EVM, are listed (with the reason) in `scripts/known_divergences.txt`. `scripts/conformance.sh`
reports them as `known divergence` without failing, and warns when a listed test no longer diverges.

### Typechecking conformance

Each file in [regression/typecheck](regression/typecheck) declares in its header whether it must be
accepted or rejected by the typechecker (for rejected files, also the error reported by solc):
```solidity
// expect: reject
// solc: Type address is not implicitly convertible to expected type address payable.
contract C { address payable x; function f(address a) public { x = a; } }
```
Known divergences (i.e., valid Solidity that tinysol rejects, because it is outside the fragment or
because of a deliberate restriction) are marked with an additional line `// tinysol: reject  (reason)`.
To typecheck all the files with both solc (which must be in the `PATH`) and tinysol, and compare
the outcomes:
```bash
scripts/typecheck_conformance.sh        # add -v to see the error messages
```
```
FILE                                               EXPECT   SOLC     TINYSOL  VERDICT
asg_addr_to_payable.sol                            reject   reject   reject   ok
...
149 ok, 0 mismatches, 11 known divergences
```

### Legacy unit tests

The former tinysol unit test format (`.t` files) is still supported by:
```bash
dune exec tinysol unittest <file>.t
```

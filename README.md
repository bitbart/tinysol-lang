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

TinySol covers a fragment of Solidity. Within this fragment, its semantics is meant to coincide
with that of Solidity, with the deliberate differences and restrictions listed below.
The tests that diverge because of them are listed in
[scripts/known_divergences.txt](scripts/known_divergences.txt).

### Gas

- TinySol does not count gas.
- `transfer` executes the `receive()` of the recipient contract (or its `fallback()`, if it has no
  `receive()`), which in the EVM only gets 2300 gas. TinySol reverts on the operations that
  always exceed it (storage writes, sending ETH), also in the functions called from there, and
  allows everything else. The abstract semantics allows such a function to run out of gas at any
  point; the interpreter never does, while the EVM does when the actual cost exceeds 2300 gas
  (e.g., two storage reads, or a call to a contract not yet accessed in the transaction).
- Low-level calls forward all the gas, as in Solidity. The option `{gas: n}`, the 63/64 rule and
  the call depth limit (1024) are not modelled.
- A transaction that exceeds the step bound of the interpreter is reverted.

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
  and the call returns `false`. Calls to accounts without code always succeed;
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

### Other differences

- integers are OCaml native integers (63 bits): no `uint256` overflow, and no overflow checks;
  integer literals in the source must fit in 63 bits (but literal expressions are evaluated with
  arbitrary precision);
- initializers of state variables (including `constant` and `immutable` ones) must be literals:
  Solidity also admits expressions (e.g., `int constant M = N + 1;`). As in Solidity, `constant`
  variables must be initialized and can never be assigned, while `immutable` variables can only
  be assigned in the constructor (possibly more than once, even when initialized, as in solc ≥ 0.8.21).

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

- [contracts/examples](contracts/examples): sample contracts (Bank, Crowdfund, Escrow, EtherStore, EtherStoreCall, PriceBet,
  SimpleTransfer, Vault), each with its Forge test (`*.t.sol`);
- [contracts/regression](contracts/regression): regression tests of specific features of tinysol
  (e.g., division, constants, `transfer`, modifiers), and of the bugs fixed along the way.

### Writing a test

Consider the sample [Bank](contracts/examples/Bank.sol) contract:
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

        payable(msg.sender).transfer(amount);
    }
}
```
A test for this contract is [Bank.t.sol](contracts/examples/Bank.t.sol):
```solidity
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank.sol";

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
dune exec tinysol test contracts/examples/Bank.t.sol
```
```
Ran 3 tests for contracts/examples/Bank.t.sol:BankTest
[PASS] test_deposit()
[PASS] test_withdraw()
[PASS] test_withdraw_zero()
Suite result: ok. 3 passed; 0 failed
```
To run them with Solidity:
```bash
forge test
```
To run all the tests (`contracts/**/*.t.sol`) on both sides, and compare the outcome of each test:
```bash
scripts/conformance.sh                       # add -v to see failure reasons
scripts/conformance.sh contracts/examples    # only the tests in a directory (or in given .t.sol files)
```
```
TEST                                                         FORGE    TINYSOL  VERDICT
contracts/examples/Bank.t.sol:BankTest::test_deposit         PASS     PASS     ok
...
15 ok, 0 mismatches, 0 failing on both sides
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
| `e.f{value: v}(args);`, `new C{value: v}(args);` | `e` is `x`, `C(e)`, `address(e)`, `payable(e)` or `this` |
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
- low-level calls cannot be performed by the test contract (they can be performed by the tested contracts);
- tinysol integers are OCaml native integers (63 bits), so large values (e.g. Forge's default
  balance of the test contract) are not modelled exactly;
- see also [Differences from Solidity](#differences-from-solidity).

### Known divergences

Tests whose outcome is expected to differ, because tinysol deliberately abstracts some aspects of
the EVM, are listed (with the reason) in `scripts/known_divergences.txt`. `scripts/conformance.sh`
reports them as `known divergence` without failing, and warns when a listed test no longer diverges.

### Legacy unit tests

The former tinysol unit test format (`.t` files) is still supported by:
```bash
dune exec tinysol unittest <file>.t
```

// expect: reject
// solc: Type enum C.E is not implicitly convertible to expected type uint256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } uint x; function f() public { x = E.B; } }

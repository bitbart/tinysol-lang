// expect: reject
// solc: Return argument type int_const 1 is not implicitly convertible to expected type (type of first return variable) bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public pure returns (bool) { return 1; } }

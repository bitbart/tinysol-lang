// expect: reject
// solc: Wrong argument count for modifier invocation: 0 arguments given but expected 1.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { modifier m(uint x) { _; } function f() public m { } }

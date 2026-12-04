// expect: reject
// solc: Cannot assign to a constant variable.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int constant N = 1; function f() public { N = 2; } }

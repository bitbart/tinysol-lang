// expect: reject
// solc: Undeclared identifier.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { y = 1; } }

// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a) public pure returns (int) { int b; b = a * 2; return b; } }

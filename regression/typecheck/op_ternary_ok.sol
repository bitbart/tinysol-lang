// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(bool c, int a) public pure returns (int) { return (c) ? a : -a; } }

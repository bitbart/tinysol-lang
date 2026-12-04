// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a) public pure returns (uint) { return uint(a) + uint(int(3)); } }

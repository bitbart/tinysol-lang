// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(uint a) public pure returns (uint) { return a * ((1 / 2) * 4); } }

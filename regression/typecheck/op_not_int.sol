// expect: reject
// solc: Built-in unary operator ! cannot be applied to type int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a) public pure returns (bool) { return !a; } }

// expect: reject
// solc: Built-in binary operator + cannot be applied to types bool and int_const 1.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(bool b) public pure returns (int) { return b + 1; } }

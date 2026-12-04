// expect: reject
// solc: Built-in binary operator && cannot be applied to types bool and int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a, bool b) public pure returns (bool) { return b && a; } }

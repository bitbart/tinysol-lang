// expect: reject
// solc: Built-in binary operator == cannot be applied to types address and int_const 0.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public pure returns (bool) { return a == 0; } }

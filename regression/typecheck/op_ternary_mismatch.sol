// expect: reject
// solc: True expression's type int256 does not match false expression's type bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(bool c, int a) public pure returns (int) { return (c) ? a : true; } }

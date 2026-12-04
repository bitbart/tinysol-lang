// expect: reject
// solc: Type int256 is not implicitly convertible to expected type bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int c, int a) public pure returns (int) { return (c) ? a : a; } }

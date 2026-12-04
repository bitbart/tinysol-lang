// expect: reject
// solc: Type int256 is not implicitly convertible to expected type bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x; function f(int a) public { if (a) x = 1; } }

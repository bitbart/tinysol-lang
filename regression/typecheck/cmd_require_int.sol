// expect: reject
// solc: No matching declaration found after argument-dependent lookup.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a) public pure { require(a); } }

// expect: reject
// solc: Member "balance" not found or not visible after argument-dependent lookup in int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a) public view returns (uint) { return a.balance; } }

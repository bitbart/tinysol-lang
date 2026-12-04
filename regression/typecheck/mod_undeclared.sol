// expect: reject
// solc: Identifier not found or not unique.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public only { } }

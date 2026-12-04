// expect: reject
// solc: Return arguments required.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public pure returns (int) { return; } }

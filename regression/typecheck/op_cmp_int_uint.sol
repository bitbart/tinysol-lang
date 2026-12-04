// expect: reject
// solc: Built-in binary operator < cannot be applied to types int256 and uint256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(int a, uint b) public pure returns (bool) { return a < b; } }

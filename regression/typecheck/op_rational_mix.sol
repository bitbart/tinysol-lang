// expect: reject
// solc: Built-in binary operator * cannot be applied to types uint256 and rational_const 1 / 2.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(uint a) public pure returns (uint) { return a * (1 / 2); } }

// expect: reject
// solc: Built-in unary operator - cannot be applied to type uint256. Unary negation is only allowed for signed integers.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(uint a) public pure returns (uint) { return -a; } }

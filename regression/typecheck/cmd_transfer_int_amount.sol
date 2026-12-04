// expect: reject
// solc: Invalid type for argument in function call. Invalid implicit conversion from int256 to uint256 requested.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address payable a, int v) public { a.transfer(v); } }

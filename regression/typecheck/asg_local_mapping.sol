// expect: reject
// solc: Data location must be "storage", "memory" or "calldata" for variable, but none was given.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { mapping (uint => uint) m; } }

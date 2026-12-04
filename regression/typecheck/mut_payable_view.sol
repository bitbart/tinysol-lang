// expect: reject
// solc: State mutability already specified as "payable".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public payable view { } }

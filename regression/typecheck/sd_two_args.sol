// expect: reject
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { selfdestruct(payable(msg.sender), 1); } }

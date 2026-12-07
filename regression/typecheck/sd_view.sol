// expect: reject
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public view { selfdestruct(payable(msg.sender)); } }

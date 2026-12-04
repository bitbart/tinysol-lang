// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { payable(msg.sender).transfer(1); } }

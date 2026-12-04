// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { mapping (address => uint) m; function f() public payable { m[msg.sender] += msg.value; m[msg.sender] -= 1; } }

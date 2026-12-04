// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public view returns (uint) { return a.balance + address(this).balance; } }

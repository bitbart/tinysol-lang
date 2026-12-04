// expect: reject
// solc: Member "balance" not found or not visible after argument-dependent lookup in contract C. Use "address(this).balance" to access this address member.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public view returns (uint) { return this.balance; } }

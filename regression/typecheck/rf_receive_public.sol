// expect: reject
// solc: Receive ether function must be defined as "external".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { receive() public payable { } }

// expect: reject
// solc: Receive ether function cannot take parameters.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { receive(uint x) external payable { } }

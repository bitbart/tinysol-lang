// expect: reject
// solc: Only constants of value type and byte array type are implemented.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { mapping (uint => uint) constant m; }

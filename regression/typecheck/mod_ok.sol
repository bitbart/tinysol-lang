// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { address o; modifier only { require(msg.sender == o); _; } function f() public only { } }

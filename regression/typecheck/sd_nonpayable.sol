// expect: reject
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public { selfdestruct(a); } }

// expect: reject
// solc: Function with same name and parameter types defined twice.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { } function f() public { } }

// expect: reject
// solc: Expected identifier but got 'external'
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int external x; }

// expect: accept
// tinysol: reject  (skip is a keyword in tinysol)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public pure returns (uint) { uint skip; return skip; } }

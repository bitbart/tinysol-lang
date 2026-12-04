// expect: accept
// tinysol: reject  (integer literals must fit in 63 bits)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f() public { x = 10000000000000000000; } }

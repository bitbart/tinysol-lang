// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f() public { x = 115792089237316195423570985008687907853269984665640564039457584007913129639936 - 1; } }

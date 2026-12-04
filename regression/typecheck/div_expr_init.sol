// expect: accept
// tinysol: reject  (initializers of state variables must be literals)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint constant N = 1; uint constant M = N + 1; }

// expect: accept
// tinysol: reject  (initializers of state variables must be nonnegative literals)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x = -1; }

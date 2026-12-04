// expect: accept
// tinysol: reject  (tuple expressions are not supported)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x; int y; function f() public { (x, y) = (y, x); } }

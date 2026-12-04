// expect: reject
// solc: Function cannot be declared as view because this expression (potentially) modifies the state.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x; function f() public view { x = 1; } }

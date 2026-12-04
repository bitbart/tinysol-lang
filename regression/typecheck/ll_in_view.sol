// expect: reject
// solc: Function cannot be declared as view because this expression (potentially) modifies the state.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public view { (bool b, ) = a.call(""); } }

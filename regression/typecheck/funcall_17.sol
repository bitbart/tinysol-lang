// expect: reject
// solc: Function cannot be declared as view because this expression (potentially) modifies the state.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public view { d.f(); }
}
contract D {
    uint x;
    function f() public { x = 1; }
}

// expect: reject
// solc: Invalid type for argument in function call. Invalid implicit conversion from int_const 1 to bool requested.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public { d.f(1); }
}
contract D {
    function f(bool b) public { }
}

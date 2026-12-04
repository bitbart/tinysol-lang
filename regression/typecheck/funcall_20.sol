// expect: reject
// solc: Invalid type for argument in function call. Invalid implicit conversion from contract C to address requested.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f(address a) public { }
    function g() public { this.f(this); }
}

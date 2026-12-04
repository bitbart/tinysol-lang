// expect: reject
// solc: Invalid type for argument in function call. Invalid implicit conversion from bool to int256 requested.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    function f(int y) public { x = y; }
    function g() public { this.f(true); }
}

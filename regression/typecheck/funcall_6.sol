// expect: reject
// solc: Wrong argument count for function call: 2 arguments given but expected 1.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    function f(int y) public { x = y; }
    function g() public { this.f(1, 2); }
}

// expect: reject
// solc: Member "f" not found or not visible after argument-dependent lookup in contract C.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    function f(int y) internal { x = y; }
    function g() public { this.f(1); }
}

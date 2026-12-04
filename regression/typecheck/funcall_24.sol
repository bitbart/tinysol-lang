// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    function f(int y) public { x = y; }
    function g(address a) public returns (address) { this.f(1); return address(this); }
}

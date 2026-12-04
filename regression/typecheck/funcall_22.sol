// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public view returns (uint) { return d.f(2) + d.h(); }
}
contract D {
    uint x;
    function f(uint n) public view returns (uint) { return n + x; }
    function h() external pure returns (uint) { return 1; }
}

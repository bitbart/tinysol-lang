// expect: accept
// tinysol: reject  (a variable cannot be assigned twice in a destructuring assignment)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() public pure returns (int, int) { return (1, 2); }
    function g() public view returns (int) { int y; (y, y) = this.f(); return y; }
}

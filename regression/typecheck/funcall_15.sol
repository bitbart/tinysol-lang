// expect: reject
// solc: Type tuple() is not implicitly convertible to expected type int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() public { }
    function g() public { int y; y = this.f(); }
}

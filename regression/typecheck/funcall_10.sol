// expect: reject
// solc: Member "f" not found or not visible after argument-dependent lookup in address.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() public { }
    function g(address a) public { a.f(); }
}

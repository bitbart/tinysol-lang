// expect: reject
// solc: Member "h" not found or not visible after argument-dependent lookup in contract C.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function g() public { this.h(); }
}

// expect: reject
// solc: Identifier not found or not unique.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public { d.f(); }
}

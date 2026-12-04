// expect: reject
// solc: Cannot set option "value" on a non-payable function type.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() public { }
    function g() public { this.f{value: 1}(); }
}

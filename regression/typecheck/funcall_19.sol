// expect: reject
// solc: Explicit type conversion not allowed from "contract D" to "address payable".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public { payable(d).transfer(1); }
}
contract D {
    function f() public { }
}

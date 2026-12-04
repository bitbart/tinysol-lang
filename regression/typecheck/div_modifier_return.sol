// expect: accept
// tinysol: reject  (return in a function whose modifier has code after _)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    uint x;
    modifier m { _; x = 1; }
    function f() public m returns (uint) { return 2; }
}

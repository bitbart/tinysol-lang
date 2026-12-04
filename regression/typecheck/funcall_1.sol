// expect: reject
// solc: Return argument type bool is not implicitly convertible to expected type (type of first return variable) uint256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    function f() public view returns (uint) { return(x>0); }
}

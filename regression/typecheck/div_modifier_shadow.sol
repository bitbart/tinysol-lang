// expect: accept
// tinysol: reject  (a parameter of the function shadows a variable used by its modifier)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    address owner;
    modifier onlyOwner { require(msg.sender == owner); _; }
    function f(address owner) public onlyOwner { }
}

//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Integer division, and arbitrary precision of literal expressions.
contract Division {
    int public x;

    // (1 / 3) * 6 is a literal expression, evaluated exactly: it equals 2
    function f(int y) public returns (int) {
        x = y * ((1 / 3) * 6);
        return x;
    }

    // here y * 1 is not a literal, so the division truncates
    function g(int y) public pure returns (int) {
        return y * 1 / 3 * 6;
    }

    function udiv(uint a, uint b) public pure returns (uint) {
        return a / b;
    }

    // signed division truncates towards zero
    function sdiv(int a, int b) public pure returns (int) {
        return a / b;
    }

    // literal subexpressions may exceed the range of the runtime integer types
    function big() public pure returns (uint) {
        return (4611686018427387902 * 4) / 8;
    }

    // comparison between literal expressions with integer values
    function cmp() public pure returns (bool) {
        return (1 / 3) * 3 == 1;
    }

    function half(uint a) public pure returns (uint) {
        return a / 2 + 7 / 2 * 2;
    }
}

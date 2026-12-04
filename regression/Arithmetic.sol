// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Arithmetic on int (int256) and uint (uint256), and conversions between them.
// As in Solidity >= 0.8, arithmetic is checked: an operation reverts when its result
// does not fit in its type. Conversions between int and uint never revert.
contract Arithmetic {
    int public si;
    uint public ui;

    function add(int a, int b) public pure returns (int) { return a + b; }
    function sub(int a, int b) public pure returns (int) { return a - b; }
    function mul(int a, int b) public pure returns (int) { return a * b; }
    function neg(int a) public pure returns (int) { return -a; }
    function div(int a, int b) public pure returns (int) { return a / b; }

    function uadd(uint a, uint b) public pure returns (uint) { return a + b; }
    function usub(uint a, uint b) public pure returns (uint) { return a - b; }
    function umul(uint a, uint b) public pure returns (uint) { return a * b; }

    // precedence and associativity
    function prec(int a, int b, int c) public pure returns (int) { return a - b - c * a + b * c / 2; }

    // uint -> int and int -> uint conversions
    function toInt(uint a) public pure returns (int) { return int(a); }
    function toUint(int a) public pure returns (uint) { return uint(a); }

    // literals in mixed expressions
    function lit(uint a) public pure returns (uint) { return a * 2 + 3 - 1; }
    function slit(int a) public pure returns (int) { return -2 * a + -3; }

    // compound assignments on state variables
    function acc(int a, uint b) public {
        si += a;
        si -= 2 * a;
        ui += b;
        ui -= 1;
    }

    // signed comparisons
    function lt(int a, int b) public pure returns (bool) { return a < b; }
    function geq(int a, int b) public pure returns (bool) { return a >= b; }
}

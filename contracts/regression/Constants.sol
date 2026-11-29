//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// State variables with initializers: constant, immutable and mutable.
contract Constants {
    uint constant MIN = 2;
    uint immutable cap = 10;
    int constant OFFSET = 3;
    bool constant ENABLED = true;
    uint public x = 5;
    int public y = 7;
    uint public total;

    function deposit() public payable {
        require(ENABLED);
        require(msg.value >= MIN);
        require(total + msg.value <= cap);
        total += msg.value;
    }

    function incX(uint n) public {
        x = x + n;
    }

    function shiftY(int n) public {
        y = y + n - OFFSET;
    }

    function isBig() public view returns (bool) {
        return x > MIN;
    }
}

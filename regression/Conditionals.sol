//SPDX-License-Identifier: GPL-3.0-only
pragma solidity >= 0.8.2;

contract Conditionals {
    address owner;
    int public x;
    bool public b;
    mapping (address => uint) public paid;

    constructor() payable { 
        owner = msg.sender;
    }

    function f1() public payable { 
        if (b && msg.sender == owner) x = x+1;
        else b=true;
    }

    function f2(address a) public {
        if (address(this).balance > 0)
            payable(a).transfer(1);
    }

    function f3(uint amt) public {
        if (address(this).balance < 8) b=false;
        else payable(msg.sender).transfer(amt);
    }

    // if without else
    function incIfPositive(int n) public {
        if (n > 0) x = x + n;
    }

    // else-if chain, with a return in each branch
    function sign(int n) public pure returns (int) {
        if (n > 0) return 1;
        else if (n < 0) return -1;
        else return 0;
    }

    // dangling else: it belongs to the innermost if
    function nested(int n) public {
        if (n >= 0)
            if (n == 0) x = 100;
            else x = 200;
    }

    // blocks in the branches, with local variables
    function blocks(int n) public {
        if (n > 10) { int y; y = n * 2; x = y; }
        else { int y; y = n - 1; x = y; b = true; }
    }

    // conditional expressions
    function max(int m, int n) public pure returns (int) {
        return (m >= n) ? m : n;
    }

    function clamp(int n) public pure returns (int) {
        return (n < 0) ? int(0) : ((n > 10) ? int(10) : n);
    }

    // short-circuit evaluation: the second operand of && and || is not
    // evaluated when the first one determines the result
    function ratioAbove2(uint n, uint d) public pure returns (bool) {
        return d != 0 && n / d > 2;
    }

    function zeroOrSmall(uint d) public pure returns (bool) {
        return d == 0 || 10 / d < 3;
    }

    function toggle() public {
        b = !b;
    }

    // a require in a branch reverts only if the branch is taken,
    // undoing all the effects of the call
    function guarded(int n) public {
        x = n;
        if (n > 5) require(b);
    }

    // a return in a branch skips the rest of the function
    function early(int n) public returns (int) {
        if (n == 0) return 0;
        x = n;
        return n + 1;
    }

    // the statements after an if without else are not part of its branch
    function afterIf(int n) public {
        if (n > 0) { x = n; }
        b = true;
    }

    // else-if chain followed by another statement
    function classify(int n) public {
        if (n < 0) x = -1;
        else if (n == 0) x = 0;
        else if (n < 10) x = 1;
        else x = 2;
        b = !b;
    }

    // conditions on mappings and msg.value
    function pay() public payable {
        if (paid[msg.sender] == 0 && msg.value >= 2) paid[msg.sender] = msg.value;
        else if (paid[msg.sender] > 0) paid[msg.sender] = paid[msg.sender] + msg.value;
        else require(false);
    }
}

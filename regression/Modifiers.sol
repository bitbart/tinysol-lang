// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract Modifiers {
    address owner;
    uint public x;
    uint public trace;      // records the execution order, one digit per step

    // modifiers can be used before they are declared
    constructor() setTrace(7) {
        owner = msg.sender;
    }

    modifier setTrace(uint t) {
        trace = t;
        _;
    }

    // without parameters, invoked with or without ()
    modifier onlyOwner {
        require(msg.sender == owner);
        _;
    }

    modifier atLeast(uint v, uint min) {
        require(v >= min);
        _;
    }

    // code before and after _
    modifier log(uint d) {
        trace = trace * 10 + d;
        _;
        trace = trace * 10 + d;
    }

    // the body is executed twice
    modifier twice() {
        _;
        _;
    }

    // the body is executed only if c holds (otherwise the function does nothing)
    modifier when(bool c) {
        if (c) { _; }
    }

    // a local variable with the same name as a local variable of the function
    modifier withLocal() {
        uint t;
        t = 5;
        _;
        x = x + t;
    }

    // a parameter with the same name as a state variable
    modifier shadow(uint x) {
        trace = x;
        _;
    }

    // state variables can be declared after functions and modifiers
    uint public y;

    function reset() public {
        x = 0;
        trace = 0;
        y = 0;
    }

    function setOwnerOnly(uint v) public onlyOwner {
        x = v;
    }

    function setOwnerOnly2(uint v) public onlyOwner() {
        x = v;
    }

    // modifier arguments can refer to the parameters of the function
    function setAtLeast(uint v) public atLeast(v, 3) {
        x = v;
    }

    // modifiers are applied from left to right
    function order() public log(1) log(2) {
        trace = trace * 10 + 3;
    }

    // modifier arguments are evaluated when the modifier is entered
    modifier incX() {
        x = x + 1;
        _;
    }

    function lazyArgs() public incX setTrace(x) {
        y = x;
    }

    function inc() public twice {
        x = x + 1;
    }

    function guarded(bool c) public when(c) {
        x = 42;
    }

    function guardedRet(bool c) public when(c) returns (uint) {
        return 42;
    }

    function locals() public withLocal {
        uint t;
        t = 10;
        x = t;
    }

    function sameTwice() public log(1) log(1) {
        trace = trace * 10 + 2;
    }

    function shadowState(uint v) public shadow(v) {
        x = v;
    }

    // a modifier that reverts undoes the effects of the previous modifiers
    function revertAfter(uint v) public log(1) atLeast(v, 10) {
        x = v;
    }

    function getWithModifier() public view onlyOwner returns (uint) {
        return x;
    }

    function pay() public payable atLeast(msg.value, 5) {
        y = msg.value;
    }
}

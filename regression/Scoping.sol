// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Scoping of local variables, parameters and state variables.
contract Scoping {
    uint public x;
    uint public y;

    // a local variable shadows the state variable with the same name
    function shadowLocal(uint v) public {
        uint x;
        x = v;
        y = x + 1;
    }

    // a parameter shadows the state variable with the same name
    function shadowParam(uint x) public { y = x * 2; }

    // a variable declared in a block is visible until the end of the block
    function blocks(uint v) public {
        { uint z; z = v; y = z; }
        { uint z; y = y + z; }
        x = v + 1;
    }

    // a variable declared in a branch is local to the branch
    function branches(bool c) public {
        if (c) { uint z; z = 5; x = z; }
        else { uint z; x = z + 7; }
    }

    // local variables are reinitialized at each call
    function fresh() public {
        uint z;
        z = z + 1;
        x = x + z;
    }

    // a local variable declared after a statement
    function late(uint v) public {
        x = v;
        uint w;
        w = x * 3;
        y = w;
    }
}

// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Scoping} from "./Scoping.sol";

contract ScopingTest is Test {
    Scoping c;

    function setUp() public {
        c = new Scoping();
    }

    function test_shadow_local() public {
        c.shadowLocal(4);
        assertEq(c.x(), 0);
        assertEq(c.y(), 5);
    }

    function test_shadow_param() public {
        c.shadowParam(4);
        assertEq(c.x(), 0);
        assertEq(c.y(), 8);
    }

    function test_blocks() public {
        c.blocks(3);
        assertEq(c.y(), 3);
        assertEq(c.x(), 4);
    }

    function test_branches() public {
        c.branches(true);
        assertEq(c.x(), 5);
        c.branches(false);
        assertEq(c.x(), 7);
    }

    function test_fresh_locals() public {
        c.fresh();
        c.fresh();
        assertEq(c.x(), 2);
    }

    function test_late_declaration() public {
        c.late(2);
        assertEq(c.x(), 2);
        assertEq(c.y(), 6);
    }
}

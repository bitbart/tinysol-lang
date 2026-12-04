// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {MultipleReturns, Other} from "./MultipleReturns.sol";

contract MultipleReturnsTest is Test {
    MultipleReturns m;
    Other o;

    function setUp() public {
        m = new MultipleReturns();
        o = new Other();
    }

    function test_issue_example() public {
        m.set(3, false);
        m.g();
        assertEq(m.x(), 6);
        assertTrue(m.b());
        m.g();
        assertEq(m.x(), 12);
        assertFalse(m.b());
    }

    function test_decl_form() public {
        m.declForm();
        assertEq(m.x(), 11);
        assertFalse(m.b());
    }

    function test_skip_components() public {
        m.skipComponents();
        assertEq(m.x(), 42);
        assertTrue(m.b());
    }

    function test_to_state() public {
        m.toState();
        assertEq(m.x(), 8);
        assertFalse(m.b());
    }

    function test_three_values() public {
        m.threeVals();
        assertEq(m.u(), 42);
        assertEq(m.a(), address(m));
    }

    function test_forward() public {
        m.set(-7, true);
        m.fromFwd();
        assertEq(m.x(), -7);
        assertTrue(m.b());
    }

    function test_default_values() public {
        m.fromNoret();
        assertEq(m.x(), 0);
        assertFalse(m.b());
    }

    function test_other_contract() public {
        m.fromOther(address(o));
        assertEq(m.x(), -3);
        assertTrue(m.b());
    }

    function test_revert() public {
        vm.expectRevert();
        m.fromRev();
        assertEq(m.x(), 0);
    }
}

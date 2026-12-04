// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Types} from "./Types.sol";

contract TypesTest is Test {
    Types c;
    address x = makeAddr("x");
    address y = makeAddr("y");

    function setUp() public {
        c = new Types();
    }

    function test_state_defaults() public {
        assertEq(c.i(), 0);
        assertEq(c.u(), 0);
        assertFalse(c.b());
        assertEq(c.a(), address(0));
        assertEq(c.ap(), address(0));
        assertEq(c.stateAsUint(), 0);
        assertEq(address(c.t()), address(0));
    }

    function test_mapping_defaults() public {
        assertFalse(c.ub(7));
        assertEq(c.ii(-7), 0);
        assertEq(c.ba(true), address(0));
        assertEq(c.au(x), 0);
    }

    function test_local_defaults() public {
        assertTrue(c.localDefaults());
    }

    function test_getters() public {
        c.set(-5, 6, true, x);
        assertEq(c.i(), -5);
        assertEq(c.u(), 6);
        assertTrue(c.b());
        assertEq(c.a(), x);
        assertEq(c.ap(), x);
        assertEq(address(c.t()), address(c));
    }

    function test_mappings() public {
        c.setMaps(-3, x);
        c.setMaps(2, y);
        c.setMaps(3, y);
        assertTrue(c.ub(9));
        assertTrue(c.ub(4));
        assertFalse(c.ub(3));
        assertEq(c.ii(-3), 3);
        assertEq(c.ii(2), -2);
        assertEq(c.ii(0), 0);
        assertEq(c.ba(false), x);
        assertEq(c.ba(true), y);
        assertEq(c.au(x), 1);
        assertEq(c.au(y), 2);
    }

    function test_enum() public {
        assertFalse(c.isDone());
        vm.expectRevert();
        c.stop();
        c.start();
        assertEq(c.stateAsUint(), 1);
        assertTrue(c.after_(0));
        assertFalse(c.after_(1));
        c.stop();
        assertTrue(c.isDone());
        assertEq(c.stateAsUint(), 2);
        vm.expectRevert();
        c.start();
    }

    function test_enum_conversion() public {
        c.setState(2);
        assertTrue(c.isDone());
        c.setState(0);
        assertEq(c.stateAsUint(), 0);
    }

    // as in Solidity, converting an out-of-range value to an enum reverts
    function test_enum_conversion_out_of_range() public {
        vm.expectRevert();
        c.setState(3);
    }
}

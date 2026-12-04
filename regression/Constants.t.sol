// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Constants} from "./Constants.sol";

contract ConstantsTest is Test {
    Constants c;
    address a = makeAddr("a");

    function setUp() public {
        vm.deal(a, 100);
        c = new Constants();
    }

    // initializers of public state variables are visible through the getters
    function test_initial_values() public {
        assertEq(c.x(), 5);
        assertEq(c.y(), 7);
        assertEq(c.total(), 0);
        assertTrue(c.isBig());
    }

    // uint constants/immutables compare with uint values (msg.value, storage)
    function test_deposit() public {
        vm.prank(a);
        c.deposit{value: 2}();
        vm.prank(a);
        c.deposit{value: 8}();
        assertEq(c.total(), 10);
        assertEq(address(c).balance, 10);
        assertEq(a.balance, 90);
    }

    function test_deposit_below_min() public {
        vm.prank(a);
        vm.expectRevert();
        c.deposit{value: 1}();
    }

    function test_deposit_above_cap() public {
        vm.prank(a);
        c.deposit{value: 6}();
        vm.prank(a);
        vm.expectRevert();
        c.deposit{value: 5}();
    }

    // arithmetic between initialized uint/int variables and arguments
    function test_arithmetic() public {
        c.incX(3);
        assertEq(c.x(), 8);
        c.shiftY(1);
        assertEq(c.y(), 5);
    }
}

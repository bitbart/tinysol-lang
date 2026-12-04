// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Modifiers} from "./Modifiers.sol";

contract ModifiersTest is Test {
    Modifiers m;
    address o = makeAddr("o");
    address a = makeAddr("a");

    function setUp() public {
        vm.deal(a, 100);
        vm.prank(o);
        m = new Modifiers();
    }

    function test_constructor() public {
        assertEq(m.trace(), 7);
    }

    function test_only_owner() public {
        vm.prank(a);
        vm.expectRevert();
        m.setOwnerOnly(1);
        vm.prank(o);
        m.setOwnerOnly(2);
        assertEq(m.x(), 2);

        vm.prank(a);
        vm.expectRevert();
        m.setOwnerOnly2(3);
        vm.prank(o);
        m.setOwnerOnly2(4);
        assertEq(m.x(), 4);
    }

    function test_view() public {
        vm.prank(o);
        m.setOwnerOnly(5);
        vm.prank(o);
        assertEq(m.getWithModifier(), 5);
        vm.prank(a);
        vm.expectRevert();
        m.getWithModifier();
    }

    function test_args() public {
        vm.expectRevert();
        m.setAtLeast(2);
        m.setAtLeast(3);
        assertEq(m.x(), 3);
    }

    function test_order() public {
        m.reset();
        m.order();
        assertEq(m.trace(), 12321);
    }

    function test_lazy_args() public {
        m.reset();
        m.lazyArgs();
        assertEq(m.x(), 1);
        assertEq(m.trace(), 1);
        assertEq(m.y(), 1);
    }

    function test_twice() public {
        m.inc();
        assertEq(m.x(), 2);
    }

    function test_guarded() public {
        m.guarded(false);
        assertEq(m.x(), 0);
        m.guarded(true);
        assertEq(m.x(), 42);
    }

    function test_guarded_ret() public {
        assertEq(m.guardedRet(true), 42);
        assertEq(m.guardedRet(false), 0);
    }

    function test_locals() public {
        m.locals();
        assertEq(m.x(), 15);
    }

    function test_same_twice() public {
        m.reset();
        m.sameTwice();
        assertEq(m.trace(), 11211);
    }

    function test_shadow() public {
        m.shadowState(8);
        assertEq(m.trace(), 8);
        assertEq(m.x(), 8);
    }

    function test_revert() public {
        m.reset();
        vm.expectRevert();
        m.revertAfter(9);
        assertEq(m.trace(), 0);
        assertEq(m.x(), 0);
        m.revertAfter(10);
        assertEq(m.trace(), 11);
        assertEq(m.x(), 10);
    }

    function test_payable() public {
        vm.prank(a);
        vm.expectRevert();
        m.pay{value: 4}();
        vm.prank(a);
        m.pay{value: 5}();
        assertEq(m.y(), 5);
        assertEq(address(m).balance, 5);
    }
}

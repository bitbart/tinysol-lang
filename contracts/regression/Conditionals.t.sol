// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Conditionals} from "./Conditionals.sol";

contract ConditionalsTest is Test {
    Conditionals c;
    address a = makeAddr("a");

    function setUp() public {
        vm.deal(a, 110);
        vm.prank(a);
        c = new Conditionals{value: 10}();
    }

    function test_scenario() public {
        assertEq(c.x(), 0);
        assertEq(address(c).balance, 10);

        // first call by the owner: sets b
        vm.prank(a);
        c.f1();
        assertEq(c.x(), 0);
        assertTrue(c.b());
        assertEq(a.balance, 100);

        // second call by the owner: increments x
        vm.prank(a);
        c.f1{value: 1}();
        assertEq(c.x(), 1);
        assertTrue(c.b());
        assertEq(a.balance, 99);
        assertEq(address(c).balance, 11);

        vm.prank(a);
        c.f2(a);
        assertEq(c.x(), 1);
        assertTrue(c.b());
        assertEq(address(c).balance, 10);
        assertEq(a.balance, 100);

        vm.prank(a);
        c.f3(3);
        assertEq(c.x(), 1);
        assertTrue(c.b());
        assertEq(address(c).balance, 7);
        assertEq(a.balance, 103);

        // balance below 8: resets b
        vm.prank(a);
        c.f3(3);
        assertEq(c.x(), 1);
        assertFalse(c.b());
        assertEq(address(c).balance, 7);
        assertEq(a.balance, 103);
    }

    function test_f1_not_owner() public {
        address b = makeAddr("b");
        vm.prank(b);
        c.f1();
        vm.prank(b);
        c.f1();
        assertEq(c.x(), 0);
        assertTrue(c.b());
    }

    function test_if_without_else() public {
        c.incIfPositive(5);
        assertEq(c.x(), 5);
        c.incIfPositive(-3);
        assertEq(c.x(), 5);
        c.incIfPositive(0);
        assertEq(c.x(), 5);
    }

    function test_else_if() public {
        assertEq(c.sign(42), 1);
        assertEq(c.sign(-42), -1);
        assertEq(c.sign(0), 0);
    }

    function test_dangling_else() public {
        c.nested(0);
        assertEq(c.x(), 100);
        c.nested(7);
        assertEq(c.x(), 200);
        // n < 0: no branch is taken
        c.nested(-1);
        assertEq(c.x(), 200);
    }

    function test_blocks() public {
        c.blocks(20);
        assertEq(c.x(), 40);
        assertFalse(c.b());
        c.blocks(3);
        assertEq(c.x(), 2);
        assertTrue(c.b());
    }

    function test_conditional_expr() public {
        assertEq(c.max(3, 8), 8);
        assertEq(c.max(8, 3), 8);
        assertEq(c.max(-5, -5), -5);
        assertEq(c.clamp(-7), 0);
        assertEq(c.clamp(7), 7);
        assertEq(c.clamp(70), 10);
    }

    function test_short_circuit() public {
        // d == 0: n / d would revert, but it is not evaluated
        assertFalse(c.ratioAbove2(10, 0));
        assertTrue(c.ratioAbove2(10, 3));
        assertFalse(c.ratioAbove2(10, 5));
        assertTrue(c.zeroOrSmall(0));
        assertTrue(c.zeroOrSmall(4));
        assertFalse(c.zeroOrSmall(2));
    }

    function test_not() public {
        c.toggle();
        assertTrue(c.b());
        c.toggle();
        assertFalse(c.b());
    }

    function test_require_in_branch() public {
        // branch not taken
        c.guarded(3);
        assertEq(c.x(), 3);
        // branch taken, b is false: the assignment to x is undone
        vm.expectRevert();
        c.guarded(10);
        assertEq(c.x(), 3);
        // branch taken, b is true
        c.toggle();
        c.guarded(10);
        assertEq(c.x(), 10);
    }

    function test_early_return() public {
        assertEq(c.early(0), 0);
        assertEq(c.x(), 0);
        assertEq(c.early(3), 4);
        assertEq(c.x(), 3);
    }

    function test_conditions_on_mapping() public {
        address d = makeAddr("d");
        vm.deal(d, 10);

        // first payment must be at least 2
        vm.prank(d);
        vm.expectRevert();
        c.pay{value: 1}();

        vm.prank(d);
        c.pay{value: 2}();
        assertEq(c.paid(d), 2);

        // further payments can be of any amount
        vm.prank(d);
        c.pay{value: 1}();
        assertEq(c.paid(d), 3);
        assertEq(d.balance, 7);
        assertEq(address(c).balance, 13);
    }

    function test_statement_after_if() public {
        c.afterIf(-1);
        assertEq(c.x(), 0);
        assertTrue(c.b());
        c.afterIf(4);
        assertEq(c.x(), 4);
        assertTrue(c.b());
    }

    function test_else_if_chain() public {
        c.classify(-3);
        assertEq(c.x(), -1);
        assertTrue(c.b());
        c.classify(0);
        assertEq(c.x(), 0);
        assertFalse(c.b());
        c.classify(5);
        assertEq(c.x(), 1);
        c.classify(50);
        assertEq(c.x(), 2);
        assertFalse(c.b());
    }
}

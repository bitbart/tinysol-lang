// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Arithmetic} from "./Arithmetic.sol";

contract ArithmeticTest is Test {
    Arithmetic c;

    function setUp() public {
        c = new Arithmetic();
    }

    function test_signed() public {
        assertEq(c.add(-3, 5), 2);
        assertEq(c.add(-3, -5), -8);
        assertEq(c.sub(3, 5), -2);
        assertEq(c.sub(-3, -5), 2);
        assertEq(c.mul(-3, 5), -15);
        assertEq(c.mul(-3, -5), 15);
        assertEq(c.neg(7), -7);
        assertEq(c.neg(-7), 7);
        assertEq(c.neg(0), 0);
    }

    function test_unsigned() public {
        assertEq(c.uadd(3, 5), 8);
        assertEq(c.usub(5, 3), 2);
        assertEq(c.usub(5, 5), 0);
        assertEq(c.umul(6, 7), 42);
        assertEq(c.umul(0, 7), 0);
    }

    // checked arithmetic: a uint cannot become negative
    function test_unsigned_underflow() public {
        vm.expectRevert();
        c.usub(3, 5);
    }

    function test_underflow_in_state() public {
        vm.expectRevert();
        c.acc(0, 0);
        assertEq(c.ui(), 0);
    }

    function test_precedence() public {
        // 10 - 3 - (4 * 10) + (3 * 4) / 2 = -27
        assertEq(c.prec(10, 3, 4), -27);
    }

    function test_conversions() public {
        assertEq(c.toInt(42), 42);
        assertEq(c.toUint(42), 42);
        assertEq(c.toUint(0), 0);
    }

    function test_literals() public {
        assertEq(c.lit(5), 12);
        assertEq(c.slit(4), -11);
    }

    function test_compound_assignments() public {
        c.acc(5, 10);
        assertEq(c.si(), -5);
        assertEq(c.ui(), 9);
        c.acc(-2, 1);
        assertEq(c.si(), -3);
        assertEq(c.ui(), 9);
    }

    function test_comparisons() public {
        assertTrue(c.lt(-5, 3));
        assertFalse(c.lt(3, -5));
        assertFalse(c.lt(-5, -5));
        assertTrue(c.geq(-5, -5));
        assertTrue(c.geq(-4, -5));
        assertFalse(c.geq(-6, -5));
    }

    // large values that fit in 63 bits behave as in Solidity
    function test_large_values() public {
        assertEq(c.umul(2147483648, 2147483647), 4611686016279904256);
        assertEq(c.mul(-2147483648, 2147483647), -4611686016279904256);
        assertEq(c.uadd(4611686018427387000, 903), 4611686018427387903);
    }

    // Known divergence: tinysol integers have 63 bits, and tinysol reverts when a result
    // does not fit in 63 bits (Solidity only reverts beyond 256 bits)
    function test_overflow_63_bits() public {
        assertGt(c.umul(4611686018427387903, 2), 4611686018427387903);
    }

    // Known divergence: Solidity converts a negative int n to the uint 2^256 + n,
    // which tinysol cannot represent: tinysol reverts
    function test_uint_of_negative() public {
        assertGt(c.toUint(-1), 0);
    }
}

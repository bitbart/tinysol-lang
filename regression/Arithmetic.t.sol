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

    // values beyond 64 bits
    function test_large_values() public {
        assertEq(c.umul(2147483648, 2147483647), 4611686016279904256);
        assertEq(c.umul(340282366920938463463374607431768211456, 170141183460469231731687303715884105728), 57896044618658097711785492504343953926634992332820282019728792003956564819968);
        assertEq(c.mul(-340282366920938463463374607431768211456, 170141183460469231731687303715884105728), -57896044618658097711785492504343953926634992332820282019728792003956564819968);
    }

    // the bounds of uint256
    function test_uint_bounds() public {
        assertEq(c.uadd(115792089237316195423570985008687907853269984665640564039457584007913129639934, 1), 115792089237316195423570985008687907853269984665640564039457584007913129639935);
        assertEq(c.usub(115792089237316195423570985008687907853269984665640564039457584007913129639935, 115792089237316195423570985008687907853269984665640564039457584007913129639935), 0);
    }

    function test_uint_add_overflow() public {
        vm.expectRevert();
        c.uadd(115792089237316195423570985008687907853269984665640564039457584007913129639935, 1);
    }

    function test_uint_mul_overflow() public {
        vm.expectRevert();
        c.umul(340282366920938463463374607431768211456, 340282366920938463463374607431768211456);
    }

    // the bounds of int256
    function test_int_bounds() public {
        assertEq(c.add(57896044618658097711785492504343953926634992332820282019728792003956564819967, -57896044618658097711785492504343953926634992332820282019728792003956564819968), -1);
        assertEq(c.sub(-57896044618658097711785492504343953926634992332820282019728792003956564819967, 1), -57896044618658097711785492504343953926634992332820282019728792003956564819968);
        assertEq(c.neg(57896044618658097711785492504343953926634992332820282019728792003956564819967), -57896044618658097711785492504343953926634992332820282019728792003956564819967);
    }

    function test_int_add_overflow() public {
        vm.expectRevert();
        c.add(57896044618658097711785492504343953926634992332820282019728792003956564819967, 1);
    }

    function test_int_sub_underflow() public {
        vm.expectRevert();
        c.sub(-57896044618658097711785492504343953926634992332820282019728792003956564819968, 1);
    }

    // -(-2^255) = 2^255 does not fit in int256
    function test_neg_int_min() public {
        vm.expectRevert();
        c.neg(-57896044618658097711785492504343953926634992332820282019728792003956564819968);
    }

    // division rounds towards zero
    function test_division() public {
        assertEq(c.div(7, 2), 3);
        assertEq(c.div(-7, 2), -3);
        assertEq(c.div(7, -2), -3);
        assertEq(c.div(-57896044618658097711785492504343953926634992332820282019728792003956564819968, 1), -57896044618658097711785492504343953926634992332820282019728792003956564819968);
    }

    function test_division_by_zero() public {
        vm.expectRevert();
        c.div(1, 0);
    }

    // (-2^255) / (-1) = 2^255 does not fit in int256
    function test_division_overflow() public {
        vm.expectRevert();
        c.div(-57896044618658097711785492504343953926634992332820282019728792003956564819968, -1);
    }

    // conversions between int and uint reinterpret the two's complement representation
    function test_uint_of_negative() public {
        assertEq(c.toUint(-1), 115792089237316195423570985008687907853269984665640564039457584007913129639935);
        assertEq(c.toUint(-57896044618658097711785492504343953926634992332820282019728792003956564819968), 57896044618658097711785492504343953926634992332820282019728792003956564819968);
    }

    function test_int_of_large_uint() public {
        assertEq(c.toInt(115792089237316195423570985008687907853269984665640564039457584007913129639935), -1);
        assertEq(c.toInt(57896044618658097711785492504343953926634992332820282019728792003956564819968), -57896044618658097711785492504343953926634992332820282019728792003956564819968);
        assertEq(c.toInt(57896044618658097711785492504343953926634992332820282019728792003956564819967), 57896044618658097711785492504343953926634992332820282019728792003956564819967);
    }
}

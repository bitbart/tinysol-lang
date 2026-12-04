// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Division} from "./Division.sol";

contract DivisionTest is Test {
    Division c;

    function setUp() public {
        c = new Division();
    }

    function test_literal_precision() public {
        assertEq(c.f(5), 10);
        assertEq(c.x(), 10);
        assertEq(c.big(), 2305843009213693951);
        assertTrue(c.cmp());
        assertEq(c.half(9), 11);
    }

    function test_truncation() public {
        assertEq(c.g(5), 6);
        assertEq(c.udiv(7, 2), 3);
        assertEq(c.udiv(2, 7), 0);
        assertEq(c.sdiv(7, 2), 3);
        assertEq(c.sdiv(-7, 2), -3);
        assertEq(c.sdiv(7, -2), -3);
        assertEq(c.sdiv(-7, -2), 3);
    }

    function test_udiv_by_zero() public {
        vm.expectRevert();
        c.udiv(1, 0);
    }

    function test_sdiv_by_zero() public {
        vm.expectRevert();
        c.sdiv(-1, 0);
    }
}

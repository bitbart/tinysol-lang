// SPDX-License-Identifier: UNLICENSED
pragma solidity ^0.8.2;

import {Test} from "forge-std/Test.sol";
import {Mappings} from "./Mappings.sol";

contract MappingsTest is Test {
    Mappings c;

    function setUp() public {
        c = new Mappings();
    }

    function test_scenario() public {
        assertEq(c.x(), 0);
        assertEq(c.m(0), 0);

        c.f(0, 1);
        assertEq(c.x(), 0);
        assertEq(c.m(0), 1);

        c.g(0);
        assertEq(c.x(), 1);
        assertEq(c.m(0), 1);

        // m[m[0]] = m[m[2]] + 3, i.e. m[1] = m[0] + 3
        c.h(0, 2);
        assertEq(c.m(1), 4);
        c.g(1);
        assertEq(c.x(), 4);
    }
}

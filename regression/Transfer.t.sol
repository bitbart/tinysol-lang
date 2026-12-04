// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import "./Transfer.sol";

contract TransferTest is Test {
    Sender s;
    address e = makeAddr("e");

    function setUp() public {
        s = new Sender{value: 100}();
    }

    function test_eoa() public {
        s.go(e);
        assertEq(e.balance, 1);
        assertEq(address(s).balance, 99);
    }

    function test_empty() public {
        Empty r = new Empty();
        s.go(address(r));
        assertEq(address(r).balance, 1);
        assertEq(address(s).balance, 99);
    }

    function test_no_receive() public {
        NoReceive r = new NoReceive();
        vm.expectRevert();
        s.go(address(r));
    }

    function test_reverting() public {
        Reverting r = new Reverting();
        vm.expectRevert();
        s.go(address(r));
    }

    function test_storage_write() public {
        Counter r = new Counter();
        vm.expectRevert();
        s.go(address(r));
        assertEq(r.x(), 0);
        assertEq(address(s).balance, 100);
    }

    function test_cond_write() public {
        CondWrite r = new CondWrite();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_one_read() public {
        OneRead r = new OneRead();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_same_read_twice() public {
        SameReadTwice r = new SameReadTwice();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_map_read() public {
        MapRead r = new MapRead();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_two_reads() public {
        TwoReads r = new TwoReads();
        vm.expectRevert();
        s.go(address(r));
    }

    function test_constant() public {
        Constant r = new Constant();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_balances() public {
        Balances r = new Balances();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_cold_balance() public {
        ColdBalance r = new ColdBalance(makeAddr("cold"));
        vm.expectRevert();
        s.go(address(r));
    }

    function test_self_call() public {
        SelfCall r = new SelfCall();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    // transfers made directly by the test contract also run receive()
    function test_direct_transfer() public {
        Empty r1 = new Empty();
        payable(address(r1)).transfer(5);
        assertEq(address(r1).balance, 5);

        Counter r2 = new Counter();
        vm.expectRevert();
        payable(address(r2)).transfer(5);
    }

    function test_fallback_only() public {
        FallbackOnly r = new FallbackOnly();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }

    function test_nonpayable_fallback() public {
        NonPayableFallback r = new NonPayableFallback();
        vm.expectRevert();
        s.go(address(r));
    }

    function test_fallback_storage_write() public {
        FallbackWrites r = new FallbackWrites();
        vm.expectRevert();
        s.go(address(r));
    }

    function test_receive_and_fallback() public {
        ReceiveAndFallback r = new ReceiveAndFallback();
        s.go(address(r));
        assertEq(address(r).balance, 1);
    }
}

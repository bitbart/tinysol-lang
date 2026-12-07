// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import "./SelfDestruct.sol";

contract SelfDestructTest is Test {
    Killer k;
    address e = makeAddr("e");

    function setUp() public {
        k = new Killer{value: 10}();
    }

    function test_to_eoa() public {
        k.kill(payable(e));
        assertEq(e.balance, 10);
        assertEq(address(k).balance, 0);
    }

    function test_to_self() public {
        k.kill(payable(address(k)));
        assertEq(address(k).balance, 10);
    }

    function test_code_kept() public {
        k.kill(payable(e));
        k.set();
        assertEq(k.x(), 7);
    }

    function test_frame_ends() public {
        k.killThenWrite(payable(e));
        assertEq(k.x(), 0);
        assertEq(e.balance, 10);
    }

    function test_no_receive() public {
        NoReceive r = new NoReceive();
        k.kill(payable(address(r)));
        assertEq(address(r).balance, 10);
    }

    function test_reverting_receive() public {
        RevertingReceive r = new RevertingReceive();
        k.kill(payable(address(r)));
        assertEq(address(r).balance, 10);
    }

    function test_observer() public {
        Observer o = new Observer();
        o.probe(address(k));
        assertEq(o.delta(), 10);
        assertEq(address(o).balance, 10);
    }

    function test_call_ret_reverts() public {
        Caller c = new Caller();
        vm.expectRevert();
        c.callRet(address(k), payable(e));
    }

    function test_call_ret_stmt_reverts() public {
        Caller c = new Caller();
        vm.expectRevert();
        c.callRetStmt(address(k), payable(e));
    }

    function test_call_kill() public {
        Caller c = new Caller();
        c.callKill(address(k), payable(e));
        assertEq(c.v(), 1);
        assertEq(e.balance, 10);
    }

    function test_lowcall_ret() public {
        Caller c = new Caller();
        c.lowCallRet(address(k), payable(e));
        assertTrue(c.ok());
        assertEq(e.balance, 10);
    }

    function test_kill_on_receive() public {
        Sender s = new Sender{value: 5}();
        KillOnReceive r = new KillOnReceive();
        vm.expectRevert();
        s.go(payable(address(r)));
        assertEq(address(s).balance, 5);
    }
}

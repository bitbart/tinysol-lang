// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// selfdestruct, as in the EVM since Cancun (EIP-6780): it sends the whole
// balance to the beneficiary without executing its code, and ends the call
// frame. The contract is not deleted (it was not created in the same
// transaction). The tests deploy the self-destructing contracts in setUp,
// which Forge executes in a separate transaction.

contract Killer {
    uint public x;

    constructor() payable { }

    function kill(address payable b) public {
        selfdestruct(b);
    }

    // the frame ends: the write is not executed
    function killThenWrite(address payable b) public {
        selfdestruct(b);
        x = 1;
    }

    // ends without returning a value: a high-level caller reverts
    function killRet(address payable b) public returns (uint) {
        selfdestruct(b);
    }

    function set() public {
        x = 7;
    }
}

// receives ETH by selfdestruct, although it has no receive() and no fallback()
contract NoReceive {
}

contract RevertingReceive {
    receive() external payable {
        require(false);
    }
}

// observes ETH arriving during its own execution, through a call
contract Observer {
    uint public delta;

    function probe(address k) public {
        uint before;
        before = address(this).balance;
        Killer(k).kill(payable(address(this)));
        delta = address(this).balance - before;
    }
}

contract Caller {
    uint public v;
    bool public ok;

    function callRet(address k, address payable b) public {
        v = Killer(k).killRet(b);
    }

    function callRetStmt(address k, address payable b) public {
        Killer(k).killRet(b);
    }

    function callKill(address k, address payable b) public {
        Killer(k).kill(b);
        v = 1;
    }

    function lowCallRet(address k, address payable b) public {
        (ok, ) = k.call(abi.encodeWithSignature("killRet(address)", b));
    }
}

// selfdestruct in a receive() executed by transfer: it always exceeds the 2300 gas stipend
contract KillOnReceive {
    receive() external payable {
        selfdestruct(payable(msg.sender));
    }
}

contract Sender {
    constructor() payable { }

    function go(address payable r) public {
        r.transfer(1);
    }
}

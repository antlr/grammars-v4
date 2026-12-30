pragma solidity ^0.8.0;

contract Base {
    uint256 public value;

    function setValue(uint256 v) public {
        value = v;
    }
}

contract Middle is Base {
    function doubleValue() public {
        value = value * 2;
    }
}

contract Derived is Base, Middle {
    function reset() public {
        value = 0;
    }
}

pragma solidity ^0.8.0;

contract EventsAndModifiers {
    event Transfer(address indexed from, address indexed to, uint256 value);
    event Approval(address indexed owner, address indexed spender, uint256 value);

    address owner;

    modifier onlyOwner {
        require(msg.sender == owner);
        _;
    }

    modifier costs(uint256 price) {
        require(msg.value >= price);
        _;
    }

    function transfer(address to, uint256 value) public onlyOwner costs(1) {
        emit Transfer(msg.sender, to, value);
    }
}

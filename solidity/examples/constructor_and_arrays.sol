pragma solidity ^0.8.0;

contract ConstructorAndArrays {
    uint256[] values;
    uint256[5] fixedValues;
    address owner;

    constructor(uint256[] memory initial) {
        owner = msg.sender;
        values = initial;
    }

    function push(uint256 v) public {
        values.push(v);
    }

    function sum() public view returns (uint256 total) {
        for (uint256 i = 0; i < values.length; i++) {
            total += values[i];
        }
    }
}

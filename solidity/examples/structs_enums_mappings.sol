pragma solidity ^0.8.0;

contract StructsEnumsMappings {
    enum Status { Pending, Active, Closed }

    struct Account {
        address owner;
        uint256 balance;
        Status status;
    }

    mapping(address => Account) accounts;
    mapping(address => mapping(address => uint256)) allowances;

    function open(address who) public {
        accounts[who] = Account(who, 0, Status.Pending);
    }
}

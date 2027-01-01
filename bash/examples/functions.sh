#!/bin/bash
# Function definitions, both accepted spellings.
greet() {
    echo "Hello, $1"
}

function farewell {
    echo "Goodbye, $1"
}

greet "Alice"
farewell "Bob"

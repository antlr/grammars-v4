#!/usr/bin/perl
use strict;
use warnings;

my $scalar = 42;
my @array  = (1, 2, 3, 4, 5);
my %hash   = (one => 1, two => 2, three => 3);

our $global_counter = 0;
local $| = 1;

$array[0] = 10;
$hash{four} = 4;

my $last_index = $#array;
my $ref_to_scalar = \$scalar;
my $deref = $$ref_to_scalar;

my $arrayref = [1, 2, 3];
my $hashref  = { a => 1, b => 2 };

print "scalar=$scalar last_index=$last_index\n";
print "deref=$deref\n";

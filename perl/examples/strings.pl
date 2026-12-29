#!/usr/bin/perl
use strict;
use warnings;

my $name = "Bob";
my $age = 30;

my $single = 'raw $name is not interpolated';
my $double = "Hi, $name, you are $age years old.";

my $q    = q/This is a q-string with 'quotes'./;
my $qq   = qq/This is a qq-string with "quotes" and $name./;
my $list = qw/alpha beta gamma/;

print "$double\n";
print "$single\n";
print "$q\n";
print "$qq\n";

my $multi =
    "line one\n" .
    "line two\n" .
    "name: $name\n";

print $multi;

print "array interpolation test: @{[ 1 + 1 ]}\n" if 0;

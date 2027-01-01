#!/usr/bin/perl
use strict;
use warnings;

my $a = 10;
my $b = 3;

print $a + $b, "\n";
print $a - $b, "\n";
print $a * $b, "\n";
print $a / $b, "\n";
print $a % $b, "\n";
print $a ** $b, "\n";

my $str1 = "foo";
my $str2 = "bar";
my $cat = $str1 . $str2;
print "$cat\n";

print "eq\n" if $str1 eq "foo";
print "ne\n" if $str1 ne $str2;

my $flag = ($a > 5) && ($b < 5);
my $flag2 = ($a > 5) || ($b > 5);
my $flag3 = !$flag;

my $maybe = undef;
my $default = $maybe // "fallback";

my $ternary = ($a > $b) ? "a wins" : "b wins";
print "$ternary\n";

my @range = (1 .. 5);
print "@range\n";

$a += 1;
$a -= 1;
$a *= 2;
$a //= 100;

#!/usr/bin/perl
use strict;
use warnings;

sub greet {
    my ($name) = @_;
    return "Hello, $name!";
}

sub add {
    my ($a, $b) = @_;
    return $a + $b;
}

my $greeting = greet("Perl");
print "$greeting\n";

my $sum = add(2, 3);
print "sum=$sum\n";

my $anon = sub {
    my ($x) = @_;
    return $x * $x;
};

print "square=", $anon->(5), "\n";

sub factorial {
    my ($n) = @_;
    return 1 if $n <= 1;
    return $n * factorial($n - 1);
}

print "5! = ", factorial(5), "\n";

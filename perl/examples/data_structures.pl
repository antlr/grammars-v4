#!/usr/bin/perl
use strict;
use warnings;

my @numbers = (5, 3, 9, 1, 7);
my @sorted = sort { $a <=> $b } @numbers;
my @doubled = map { $_ * 2 } @numbers;
my @evens = grep { $_ % 2 == 0 } @numbers;

print "sorted=@sorted\n";
print "doubled=@doubled\n";
print "evens=@evens\n";

my %config = (
    host => "localhost",
    port => 8080,
);

for my $key (sort keys %config) {
    print "$key = $config{$key}\n";
}

my $matrix = [ [1, 2], [3, 4] ];
print $matrix->[0][1], "\n";
print $matrix->[1]->[0], "\n";

my $record = { name => "Alice", tags => ["a", "b"] };
print $record->{name}, "\n";
print $record->{tags}[0], "\n";

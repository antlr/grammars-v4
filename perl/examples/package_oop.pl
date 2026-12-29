#!/usr/bin/perl
use strict;
use warnings;

package Animal;

sub new {
    my ($class, %args) = @_;
    my $self = { name => $args{name} };
    return bless $self, $class;
}

sub speak {
    my ($self) = @_;
    return $self->{name} . " makes a noise.";
}

package Dog;

our @ISA = ("Animal");

sub speak {
    my ($self) = @_;
    return $self->{name} . " barks.";
}

package main;

my $animal = Animal->new(name => "Generic");
my $dog = Dog->new(name => "Rex");

print $animal->speak(), "\n";
print $dog->speak(), "\n";

print "is dog defined: ", defined($dog) ? "yes" : "no", "\n";
print "exists name: ", exists($dog->{name}) ? "yes" : "no", "\n";
delete $dog->{name};

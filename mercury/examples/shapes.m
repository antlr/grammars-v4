% A discriminated union with constructors that carry arguments
% (a parameterised algebraic data type), and a func that pattern
% matches across clauses rather than via an explicit disjunction.
:- module shapes.
:- interface.

:- type shape
    --->    circle(float)
    ;       rectangle(float, float)
    ;       triangle(float, float, float).

:- func area(shape) = float.

:- implementation.

area(circle(Radius)) = 3.14159 * Radius * Radius.
area(rectangle(Width, Height)) = Width * Height.
area(triangle(Base, Height, _)) = 0.5 * Base * Height.

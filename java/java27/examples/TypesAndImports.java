package coverage;

import java.util.*;
import static java.lang.Math.PI;
import static java.lang.Math.*;

@Deprecated
sealed class Shape extends Object implements java.io.Serializable permits Circle, Rectangle {
    static { }
    { }

    Shape() { }

    double area() { return PI; }
}

final class Circle extends Shape { }
final class Rectangle extends Shape { }

interface Marker extends java.io.Serializable { }
sealed interface SealedMarker extends Marker permits MarkerImpl { }
final class MarkerImpl implements SealedMarker { }

class Generic<T extends Number & java.io.Serializable> {
    java.util.Map.Entry<String, T> entry;
}

class when { }

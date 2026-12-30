sealed interface Shape permits Circle, Square, Rectangle {
}

record Circle(double radius) implements Shape {
}

record Square(double side) implements Shape {
}

record Rectangle(double width, double height) implements Shape {
}

public class RecordsAndSealed {

    static double area(Shape shape) {
        if (shape instanceof Circle c) {
            return Math.PI * c.radius() * c.radius();
        }
        if (shape instanceof Square s) {
            return s.side() * s.side();
        }
        if (shape instanceof Rectangle r) {
            return r.width() * r.height();
        }
        return 0.0;
    }

    public static void main(String[] args) {
        var shapes = new Shape[] {
            new Circle(2.0),
            new Square(3.0),
            new Rectangle(4.0, 5.0)
        };

        for (var shape : shapes) {
            System.out.println(area(shape));
        }
    }
}

namespace ns {
class Shape {
public:
    virtual double area() const = 0;
    virtual ~Shape() {}
};
class Circle : public Shape {
    double r;
public:
    Circle(double r_) : r(r_) {}
    double area() const override { return 3.14159 * r * r; }
};
}
double compute(ns::Shape *s) { return s->area(); }

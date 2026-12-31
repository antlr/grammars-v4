"""Example 2: old-style and new-style classes, inheritance, properties."""


class OldStyleAnimal:
    sound = 'generic sound'

    def __init__(self, name):
        self.name = name

    def speak(self):
        return '%s says %s' % (self.name, self.sound)


class Animal(object):
    """New-style base class."""

    def __init__(self, name):
        self._name = name

    def get_name(self):
        return self._name

    def set_name(self, value):
        self._name = value

    name = property(get_name, set_name)

    def __str__(self):
        return 'Animal(%s)' % self._name

    def __repr__(self):
        return self.__str__()


class Dog(Animal):
    def __init__(self, name, breed):
        super(Dog, self).__init__(name)
        self.breed = breed

    def speak(self):
        return '%s the %s says Woof!' % (self.name, self.breed)

    def __eq__(self, other):
        return isinstance(other, Dog) and self.name == other.name

    def __add__(self, other):
        return Dog(self.name + other.name, self.breed)


class Cat(Animal, OldStyleAnimal):
    sound = 'Meow'


def main():
    old = OldStyleAnimal('Rex')
    print old.speak()

    d = Dog('Fido', 'Labrador')
    print d.speak()
    print str(d)
    print repr(d)

    d2 = Dog('Rover', 'Poodle')
    print d == d2
    combo = d + d2
    print combo.name

    c = Cat('Whiskers')
    print isinstance(c, Animal)


if __name__ == '__main__':
    main()

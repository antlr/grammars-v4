extends Object

func describe(x):
    match x:
        1:
            print("one")
        2, 3:
            print("two or three")
        var y:
            print(y)
        _:
            print("other")

func describe_list(x):
    match x:
        [1, 2]:
            print("exactly 1 2")
        [1, 2 ..]:
            print("starts with 1 2")
        _:
            pass

func describe_dict(x):
    match x:
        {"key": var v}:
            print(v)
        {}:
            print("empty")
        _:
            pass

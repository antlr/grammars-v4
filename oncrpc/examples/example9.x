struct Pair {
    int first;
    int second;
};

struct Container {
    Pair data;
    Pair *optional;
};

program CONTAINERSVC {
    version CONTAINERVERS {
        void store(Container) = 1;
        Container fetch(void) = 2;
    } = 1;
} = 200007;

int classify(int x){
    switch (x) {
        case 0:
            return 0;
        case 1 .. 5:
            return 1;
        default:
            return 2;
    }
}

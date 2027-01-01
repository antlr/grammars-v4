union Value switch (int kind) {
    case 0:
        int ival;
    case 1:
    case 2:
        double dval;
    default:
        void;
};

program UNIONSVC {
    version UNIONVERS {
        Value getValue(int) = 1;
    } = 1;
} = 200002;

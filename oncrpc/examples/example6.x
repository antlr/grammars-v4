const HEXCONST = 0xFF;
const OCTCONST = 0777;
const NEGCONST = -1;

typedef int intvec[10];

struct Matrix {
    intvec rows<HEXCONST>;
};

program MATHSVC {
    version MATHVERS {
        Matrix identity(void) = 1;
    } = 1;
} = 200004;

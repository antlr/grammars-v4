struct Measurement {
    float f;
    double d;
    quadruple q;
    bool flag;
};

program SENSOR {
    version SENSORVERS1 {
        Measurement read(void) = 1;
    } = 1;
    version SENSORVERS2 {
        Measurement read(void) = 1;
        void calibrate(int, int) = 2;
        bool isReady(void) = 3;
    } = 2;
} = 200005;

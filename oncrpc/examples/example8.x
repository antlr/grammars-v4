typedef string anystring<>;

enum Status {
    OK = 0,
    FAIL = 1
};

struct Response {
    Status status;
    anystring message;
    unsigned hyper timestamp;
};

program LOGSVC {
    version LOGVERS {
        Response log(anystring) = 1;
    } = 1;
} = 200006;

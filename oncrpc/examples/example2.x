const MAXNAMELEN = 255;

typedef string filename<MAXNAMELEN>;

struct FileAttr {
    unsigned int size;
    unsigned int mode;
};

program FILESERVICE {
    version FILEVERS {
        FileAttr getattr(filename) = 1;
        void setattr(filename, FileAttr) = 2;
    } = 1;
} = 200000;

IMPORT $;
IMPORT $, Std;
IMPORT MyModule;
IMPORT $.^.MyOtherModule;
IMPORT $.^.^.SomeOtherModule;
IMPORT SomeFolder.SomeFile;
IMPORT SomeReallyLongFolderName AS SN;
IMPORT ^ AS root;
IMPORT Def1, Def2 FROM Fred;
IMPORT * FROM Fred;
IMPORT Python;

EXPORT Definition1 := 5;
SHARED Definition2 := Definition1 + 5;
LocalDef := 5;
EXPORT Definition4 := LocalDef + 5;

package MetadataAllocationExample {

    part def Function {
        attribute description : String;
    }

    part def Hardware {
        attribute cost : Real;
    }

    allocation def FunctionToHardware {
        attribute notes : String;
    }

    part braking : Function;
    part brakeDisc : Hardware;

    allocate braking to brakeDisc;

    metadata def ReviewStatus {
        attribute reviewed : Boolean;
        attribute reviewer : String;
    }
}

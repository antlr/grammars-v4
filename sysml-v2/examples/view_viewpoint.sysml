package ViewViewpointExample {

    part def Vehicle {
        attribute mass : Real;
    }

    viewpoint def StructuralViewpoint {
        subject vehicle : Vehicle;
    }

    rendering def TableRendering {
        attribute title : String;
    }

    view structureView {
        render TableRendering;
    }
}

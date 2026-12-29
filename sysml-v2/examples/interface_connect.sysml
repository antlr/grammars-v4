package InterfaceConnectExample {

    port def DataPort {
        attribute value : Real;
    }

    part def Sensor {
        port dataOut : DataPort;
    }

    part def Controller {
        port dataIn : DataPort;
    }

    interface def DataInterface {
        attribute bandwidth : Real;
    }

    part sensorPart : Sensor;
    part controllerPart : Controller;

    interface dataLink connect sensorPart.dataOut to controllerPart.dataIn;
}

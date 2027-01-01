package ConnectionBindExample {

    connection def PowerLink {
        attribute voltage : Real;
    }

    part def Battery {
        attribute charge : Real;
    }

    part def Motor {
        attribute speed : Real;
    }

    part battery : Battery;
    part motor : Motor;

    connect battery to motor;

    attribute speedSetpoint : Real;
    attribute motorSpeed : Real;

    bind speedSetpoint = motorSpeed;
}

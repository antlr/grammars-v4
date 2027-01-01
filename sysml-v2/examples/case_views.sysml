package CaseViewsExample {

    part def Vehicle {
        attribute topSpeed : Real;
    }

    analysis def PerformanceAnalysis {
        subject vehicle : Vehicle;

        objective checkSpeed {
            doc /* Confirm vehicle meets the top speed target */
        }
    }

    verification def SpeedVerification {
        subject vehicle : Vehicle;
    }

    use case def DriveVehicle {
        subject vehicle : Vehicle;
        actor driver;
    }

    case def InspectVehicle {
        subject vehicle : Vehicle;
    }
}

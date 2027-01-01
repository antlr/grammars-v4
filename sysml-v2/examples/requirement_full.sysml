package RequirementFullExample {

    part def Toaster {
        attribute maxTemp : Real;
    }

    requirement def SafetyRequirement {
        doc /* The toaster must never exceed a safe operating temperature */

        subject toaster : Toaster;
        actor operator;
        stakeholder manufacturer;

        require constraint { toaster::maxTemp <= 250.0 }
        assume constraint { toaster::maxTemp >= 0.0 }

        frame concern {
            doc /* Overheating is a safety concern */
        }
    }
}

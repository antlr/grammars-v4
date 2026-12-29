package StateMachineExample {

    state def LightState {
        entry action turnOn;
        do action monitor;
        exit action turnOff;

        state off;
        state on;
    }

    part def Light {
        state lightState : LightState;
        attribute brightness : Real;
    }
}

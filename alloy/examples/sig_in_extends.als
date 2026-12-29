sig Animal { }

sig Dog in Animal { }

sig Cat in Animal + Dog { }

fact { all a: Animal | some a.~map }

sig Rel { map: set Animal }

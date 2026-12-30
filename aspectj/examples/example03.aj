aspect DeclareAspect {
    declare parents: com.example.Service implements java.io.Serializable;

    declare warning: call(* java.util.Vector.addElement(..)) : "don't use Vector";

    declare error: call(* java.util.Vector.removeElement(..)) : "do not remove";
}

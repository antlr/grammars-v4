@0xdbb9ad1f14bf0b36;

using Cxx = import "/capnp/c++.capnp";
$Cxx.namespace("rpcdemo");

interface Calculator {
  evaluate @0 (expression :Expression) -> (value :Float64);

  struct Expression {
    union {
      literal @0 :Float64;
      previousResult @1 :Float64;
      call @2 :Call;
    }

    struct Call {
      function @0 :Int32;
      params @1 :List(Float64);
    }
  }
}

interface Logger extends (Calculator) {
  log @0 (message :Text, level :Int32 = 0) -> ();
}

annotation docComment(field) :Text;

const defaultTimeoutMs :Int32 = 5000;
const retryAttempts :Int32 = -3;

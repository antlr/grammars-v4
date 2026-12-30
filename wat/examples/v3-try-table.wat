(module
  (tag $error (param i32))
  (func $catch (result i32)
    block (result i32)
      try_table (result i32) (catch $error 0)
        i32.const 7
        throw $error
        i32.const 0
      end
    end))

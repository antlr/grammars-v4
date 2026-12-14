(module $arrays.wasm
  (type (;0;) (func))
  (type (;1;) (func (param i32 i32 i32) (result i32)))
  (type (;2;) (func (param i32 i32) (result i32)))
  (func $__wasm_call_ctors (type 0))
  (func $find_first (type 1) (param i32 i32 i32) (result i32)
    (local i32 i32)
    block  ;; label = @1
      local.get 1
      i32.const 1
      i32.lt_s
      br_if 0 (;@1;)
      local.get 0
      local.set 0
      i32.const 0
      local.set 3
      loop  ;; label = @2
        local.get 3
        local.set 3
        block  ;; label = @3
          local.get 0
          local.tee 0
          i32.load
          local.get 2
          i32.ne
          br_if 0 (;@3;)
          local.get 3
          return
        end
        local.get 0
        i32.const 4
        i32.add
        local.set 0
        local.get 3
        i32.const 1
        i32.add
        local.tee 4
        local.set 3
        local.get 1
        local.get 4
        i32.ne
        br_if 0 (;@2;)
      end
    end
    i32.const -1)
  (func $checksum (type 2) (param i32 i32) (result i32)
    (local i32 i32 i32)
    block  ;; label = @1
      block  ;; label = @2
        local.get 1
        i32.const 1
        i32.ge_s
        br_if 0 (;@2;)
        i32.const 0
        local.set 2
        br 1 (;@1;)
      end
      local.get 0
      local.set 0
      local.get 1
      local.set 1
      i32.const 0
      local.set 3
      loop  ;; label = @2
        local.get 3
        i32.const 33
        i32.mul
        local.get 0
        local.tee 0
        i32.load8_u
        i32.xor
        local.tee 3
        local.set 2
        local.get 0
        i32.const 1
        i32.add
        local.set 0
        local.get 1
        i32.const -1
        i32.add
        local.tee 4
        local.set 1
        local.get 3
        local.set 3
        local.get 4
        br_if 0 (;@2;)
      end
    end
    local.get 2)
  (memory (;0;) 2)
  (global $__stack_pointer (mut i32) (i32.const 66560))
  (global (;1;) i32 (i32.const 1024))
  (global (;2;) i32 (i32.const 1024))
  (global (;3;) i32 (i32.const 1024))
  (global (;4;) i32 (i32.const 66560))
  (global (;5;) i32 (i32.const 1024))
  (global (;6;) i32 (i32.const 66560))
  (global (;7;) i32 (i32.const 131072))
  (global (;8;) i32 (i32.const 0))
  (global (;9;) i32 (i32.const 1))
  (export "memory" (memory 0))
  (export "__wasm_call_ctors" (func $__wasm_call_ctors))
  (export "find_first" (func $find_first))
  (export "checksum" (func $checksum))
  (export "__dso_handle" (global 1))
  (export "__data_end" (global 2))
  (export "__stack_low" (global 3))
  (export "__stack_high" (global 4))
  (export "__global_base" (global 5))
  (export "__heap_base" (global 6))
  (export "__heap_end" (global 7))
  (export "__memory_base" (global 8))
  (export "__table_base" (global 9)))

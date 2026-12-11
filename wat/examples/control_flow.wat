(module $control_flow.wasm
  (type (;0;) (func))
  (type (;1;) (func (param i32) (result i32)))
  (type (;2;) (func (param i32 i32 i32) (result i32)))
  (func $__wasm_call_ctors (type 0))
  (func $classify (type 1) (param i32) (result i32)
    (local i32)
    i32.const 10
    local.set 1
    block  ;; label = @1
      block  ;; label = @2
        block  ;; label = @3
          block  ;; label = @4
            local.get 0
            br_table 3 (;@1;) 0 (;@4;) 2 (;@2;) 2 (;@2;) 1 (;@3;) 2 (;@2;)
          end
          i32.const 20
          return
        end
        i32.const 40
        return
      end
      i32.const 99
      i32.const -1
      local.get 0
      i32.const -1
      i32.gt_s
      select
      local.set 1
    end
    local.get 1)
  (func $clamp (type 2) (param i32 i32 i32) (result i32)
    local.get 1
    local.get 0
    local.get 2
    local.get 0
    local.get 2
    i32.lt_s
    select
    local.get 0
    local.get 1
    i32.lt_s
    select)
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
  (export "classify" (func $classify))
  (export "clamp" (func $clamp))
  (export "__dso_handle" (global 1))
  (export "__data_end" (global 2))
  (export "__stack_low" (global 3))
  (export "__stack_high" (global 4))
  (export "__global_base" (global 5))
  (export "__heap_base" (global 6))
  (export "__heap_end" (global 7))
  (export "__memory_base" (global 8))
  (export "__table_base" (global 9)))

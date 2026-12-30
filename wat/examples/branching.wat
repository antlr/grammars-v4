(module
  (func $countdown (param $n i32) (result i32)
    (local $count i32)
    local.get $n
    local.set $count
    block $exit
      loop $repeat
        local.get $count
        i32.eqz
        br_if $exit
        local.get $count
        i32.const 1
        i32.sub
        local.tee $count
        drop
        br $repeat
      end
    end
    local.get $count)
  (func $choose (param $index i32) (result i32)
    block $default
      block $first
        block $second
          local.get $index
          br_table $first $second $default
        end
        i32.const 20
        return
      end
      i32.const 10
      return
    end
    i32.const 99)
  (func $max (param i32 i32) (result i32)
    local.get 0
    local.get 1
    local.get 0
    local.get 1
    i32.gt_s
    select)
  (export "countdown" (func $countdown))
  (export "choose" (func $choose)))

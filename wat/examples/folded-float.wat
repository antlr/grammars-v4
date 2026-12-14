(module
  (func $hypotenuse (param $x f64) (param $y f64) (result f64)
    (f64.sqrt
      (f64.add
        (f64.mul (local.get $x) (local.get $x))
        (f64.mul (local.get $y) (local.get $y)))))
  (func $choose (param $flag i32) (result f32)
    (if (result f32) (local.get $flag)
      (then (f32.const 1.5))
      (else (f32.const -2.25))))
  (func $convert (param i64) (result f64)
    local.get 0
    f64.convert_i64_s)
  (export "hypotenuse" (func $hypotenuse))
  (export "choose" (func $choose)))

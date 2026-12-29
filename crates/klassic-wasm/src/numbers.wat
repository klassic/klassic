;; The low word of a boxed number is its address, the payload is exactly
;; eight bytes. Canonicalize small integers back to immediates on every path.
(func $word (param $v i64) (result i64)
 local.get $v call $tag i32.const 11 i32.eq
 if local.get $v i32.wrap_i64 i64.load return end local.get $v)
(func $wide (param $v i64) (result i64) (local $p i32)
 local.get $v local.get $v i32.wrap_i64 i64.extend_i32_s i64.eq if local.get $v return end
 i32.const 8 call $alloc local.tee $p local.get $v i64.store
 local.get $p i64.extend_i32_u i64.const 47244640256 i64.or)
(func $float (param $v f64) (result i64) (local $p i32)
 i32.const 8 call $alloc local.tee $p local.get $v f64.store
 local.get $p i64.extend_i32_u i64.const 51539607552 i64.or)
(func $floating (param i64) (result i32) local.get 0 call $tag i32.const 12 i32.eq)
(func $real (param $v i64) (result f64)
 local.get $v call $floating if local.get $v i32.wrap_i64 f64.load return end
 local.get $v call $word f64.convert_i64_s)
(func $long_add (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $a local.get $b i64.add local.tee $v local.get $a i64.xor
 local.get $v local.get $b i64.xor i64.and i64.const 0 i64.lt_s if call $overflow end local.get $v)
(func $long_sub (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $a local.get $b i64.sub local.tee $v local.get $a i64.xor
 local.get $a local.get $b i64.xor i64.and i64.const 0 i64.lt_s if call $overflow end local.get $v)
(func $long_mul (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $b i64.eqz if i64.const 0 return end
 local.get $a i64.const -9223372036854775808 i64.eq local.get $b i64.const -1 i64.eq i32.and if call $overflow end
 local.get $a local.get $b i64.mul local.tee $v local.get $b i64.div_s local.get $a i64.ne if call $overflow end local.get $v)
(func $ulong_add (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $a local.get $b i64.add local.tee $v local.get $a i64.lt_u if call $overflow end local.get $v)
(func $ulong_sub (param $a i64) (param $b i64) (result i64)
 local.get $a local.get $b i64.lt_u if call $overflow end local.get $a local.get $b i64.sub)
(func $ulong_mul (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $b i64.eqz if i64.const 0 return end
 local.get $a local.get $b i64.mul local.tee $v local.get $b i64.div_u local.get $a i64.ne if call $overflow end local.get $v)
(func $narrow (param $v i64) (param $min i64) (param $max i64) (result i64)
 local.get $v call $word local.get $min i64.lt_s local.get $v call $word local.get $max i64.gt_s i32.or
 if call $overflow end local.get $v)
(func $shift (param $a i64) (param $b i64) (param $bits i64) (param $left i32) (param $signed i32) (result i64)
 (local $n i64)
 local.get $b local.get $bits i64.ge_u if call $overflow end
 i64.const 64 local.get $bits i64.sub local.set $n
 local.get $a call $word local.set $a
 local.get $left if
  local.get $a local.get $b i64.shl local.get $n i64.shl local.set $a
  local.get $n local.set $b
 end
 local.get $signed if (result i64)
  local.get $a local.get $b i64.shr_s
 else local.get $a local.get $b i64.shr_u end call $wide)
(func $neg (param $a i64) (result i64)
 local.get $a call $floating if local.get $a call $real f64.neg call $float return end
 i64.const 0 local.get $a i64.sub call $checked)
(func $abs (param $a i64) (result i64)
 local.get $a call $floating if local.get $a call $real f64.abs call $float return end
 local.get $a call $word i64.const 0 i64.lt_s if i64.const 0 local.get $a call $word call $long_sub call $wide return end local.get $a)

(func $sub (param $a i64) (param $b i64) (result i64)
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.sub call $float
 else local.get $a call $word local.get $b call $word i64.sub call $checked end)

(func $mul (param $a i64) (param $b i64) (result i64)
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.mul call $float
 else local.get $a call $word local.get $b call $word i64.mul call $checked end)

(func $div (param $a i64) (param $b i64) (result i64)
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.div call $float
 else local.get $a call $word local.get $b call $word call $nonzero i64.div_s call $checked end)

(func $lt (param $a i64) (param $b i64) (result i64)
 local.get $a call $tag i32.const 2 i32.eq local.get $a call $tag i32.const 6 i32.eq i32.or if
   local.get $a local.get $b call $ordering i32.const 0 i32.lt_s call $bool return end
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.lt call $bool
 else local.get $a call $word local.get $b call $word i64.lt_s call $bool end)

(func $le (param $a i64) (param $b i64) (result i64)
 local.get $a call $tag i32.const 2 i32.eq local.get $a call $tag i32.const 6 i32.eq i32.or if
   local.get $a local.get $b call $ordering i32.const 0 i32.le_s call $bool return end
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.le call $bool
 else local.get $a call $word local.get $b call $word i64.le_s call $bool end)

(func $gt (param $a i64) (param $b i64) (result i64)
 local.get $a call $tag i32.const 2 i32.eq local.get $a call $tag i32.const 6 i32.eq i32.or if
   local.get $a local.get $b call $ordering i32.const 0 i32.gt_s call $bool return end
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.gt call $bool
 else local.get $a call $word local.get $b call $word i64.gt_s call $bool end)

(func $ge (param $a i64) (param $b i64) (result i64)
 local.get $a call $tag i32.const 2 i32.eq local.get $a call $tag i32.const 6 i32.eq i32.or if
   local.get $a local.get $b call $ordering i32.const 0 i32.ge_s call $bool return end
 local.get $a call $floating local.get $b call $floating i32.or if (result i64)
   local.get $a call $real local.get $b call $real f64.ge call $bool
 else local.get $a call $word local.get $b call $word i64.ge_s call $bool end)

(global $seed (mut i64) (i64.const 0))
(func $random (param $bound i64) (result i64)
 local.get $bound i64.const 1 i64.lt_s if unreachable end
 global.get $seed i64.const 6364136223846793005 i64.mul i64.const 1442695040888963407 i64.add global.set $seed
 global.get $seed i64.const 32 i64.shr_u local.get $bound i64.rem_u)
(func $gcd (param $a i64) (param $b i64) (result i64) (local $t i64)
 block loop local.get $b i64.eqz br_if 1
  local.get $a local.get $b i64.rem_s local.set $t
  local.get $b local.set $a local.get $t local.set $b br 0
 end end local.get $a call $abs call $word call $checked)
(func $pow (param $a i64) (param $b i64) (result i64) (local $v i64)
 local.get $b i64.const 0 i64.lt_s if unreachable end
 i64.const 1 local.set $v
 block loop local.get $b i64.eqz br_if 1
  local.get $b i32.wrap_i64 i32.const 1 i32.and if local.get $a local.get $v i64.mul call $checked local.set $v end
  local.get $b i64.const 1 i64.shr_u local.tee $b i64.eqz br_if 1
  local.get $a local.get $a i64.mul call $checked local.set $a br 0
 end end local.get $v)
(func $space (param $ch i32) (result i32)
 local.get $ch i32.const 32 i32.eq local.get $ch i32.const 9 i32.sub i32.const 4 i32.le_u i32.or)
(func $read_int (param $s i64) (param $wide i32) (param $test i32) (result i64)
 (local $p i32) (local $end i32) (local $neg i32) (local $d i32) (local $v i64) (local $limit i64)
 local.get $s i32.wrap_i64 local.tee $p i32.load local.get $p i32.const 4 i32.add local.tee $p i32.add local.set $end
 block $bad
  block loop
   local.get $p local.get $end i32.ge_u br_if $bad
   local.get $p i32.load8_u call $space i32.eqz br_if 1
   local.get $p i32.const 1 i32.add local.set $p br 0
  end end
  block loop
   local.get $end i32.const 1 i32.sub i32.load8_u call $space i32.eqz br_if 1
   local.get $end i32.const 1 i32.sub local.set $end br 0
  end end
  local.get $p i32.load8_u i32.const 45 i32.eq local.tee $neg
  local.get $p i32.load8_u i32.const 43 i32.eq i32.or if
   local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.ge_u br_if $bad
  end
  i64.const 9223372036854775807 i64.const 2147483647 local.get $wide select local.get $neg i64.extend_i32_u i64.add local.set $limit
  loop
   local.get $p i32.load8_u i32.const 48 i32.sub local.tee $d i32.const 9 i32.gt_u br_if $bad
   local.get $v local.get $limit local.get $d i64.extend_i32_u i64.sub i64.const 10 i64.div_u i64.gt_u br_if $bad
   local.get $v i64.const 10 i64.mul local.get $d i64.extend_i32_u i64.add local.set $v
   local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.lt_u br_if 0
  end
  local.get $test if i32.const 1 call $bool return end
  i64.const 0 local.get $v i64.sub local.get $v local.get $neg select call $wide return
 end
 local.get $test if i32.const 0 call $bool return end local.get $s call $trim local.get $wide call $parse_error unreachable)

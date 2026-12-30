;; Shortest round-trip decimal conversion. Work in exact integers R / S
;; with margins to the lower and upper rounding midpoints. No imports or
;; managed calls while the five 4096-bit scratch values are in use.
(global $R i32 (i32.const 160))
(global $S i32 (i32.const 672))
(global $Lo i32 (i32.const 1184))
(global $Hi i32 (i32.const 1696))
(global $Tmp i32 (i32.const 2208))
(global $digits i32 (i32.const 2720))
(data (i32.const 100) "\03\00\00\00NaN\03\00\00\00inf\04\00\00\00-inf")
(func $times (param $p i32) (param $k i64) (local $end i32) (local $carry i64)
 local.get $p i32.const 512 i32.add local.set $end
 loop
  local.get $p local.get $p i64.load32_u local.get $k i64.mul local.get $carry i64.add local.tee $carry i64.store32
  local.get $carry i64.const 32 i64.shr_u local.set $carry
  local.get $p i32.const 4 i32.add local.tee $p local.get $end i32.lt_u br_if 0
 end)
(func $compare (param $a i32) (param $b i32) (result i32) (local $i i32) (local $x i32) (local $y i32)
 i32.const 512 local.set $i
 loop
  local.get $i i32.const 4 i32.sub local.set $i
  local.get $a local.get $i i32.add i32.load local.tee $x
  local.get $b local.get $i i32.add i32.load local.tee $y i32.ne
  if i32.const 1 i32.const -1 local.get $x local.get $y i32.gt_u select return end
  local.get $i br_if 0
 end i32.const 0)
(func $minus (param $a i32) (param $b i32) (local $end i32) (local $borrow i64)
 local.get $a i32.const 512 i32.add local.set $end
 loop
  local.get $a local.get $a i64.load32_u local.get $borrow i64.sub local.get $b i64.load32_u i64.sub local.tee $borrow i64.store32
  local.get $borrow i64.const 63 i64.shr_u local.set $borrow
  local.get $b i32.const 4 i32.add local.set $b
  local.get $a i32.const 4 i32.add local.tee $a local.get $end i32.lt_u br_if 0
 end)
(func $scale (param $factor i64)
 global.get $R local.get $factor call $times
 global.get $Lo local.get $factor call $times
 global.get $Hi local.get $factor call $times)
(func $places (param $m i64) (param $exp i32) (param $precision i32)
 (result i32 i32) (local $power i32) (local $n i32) (local $digit i32) (local $odd i32)
 (local $low i32) (local $high i32) (local $shift i32)
 global.get $R i32.const 0 i32.const 2584 memory.fill
 local.get $m i32.wrap_i64 i32.const 1 i32.and local.set $odd
 global.get $R local.get $m i64.const 2 i64.shl i64.store
 global.get $S i32.const 1 i32.store
 global.get $Hi i32.const 2 i32.store
 global.get $Lo i32.const 1 i32.const 2
 local.get $m i64.const 1 local.get $precision i64.extend_i32_u i64.shl i64.eq
 local.get $exp i32.const 1 i32.gt_s i32.and select i32.store
 local.get $m i64.eqz if global.get $digits i32.const 48 i32.store8 i32.const 1 i32.const 0 return end
 local.get $exp i32.const 1 local.get $exp select
 i32.const 127 i32.const 1023 local.get $precision i32.const 23 i32.eq select i32.sub
 local.get $precision i32.sub i32.const 2 i32.sub local.set $exp
 block loop
  local.get $exp i32.eqz br_if 1
  local.get $exp i32.const 0 i32.lt_s if
   i32.const 0 local.get $exp i32.sub local.set $shift
  else local.get $exp local.set $shift end
  local.get $shift i32.const 30 i32.gt_s if i32.const 30 local.set $shift end
  local.get $exp i32.const 0 i32.lt_s if
   global.get $S i64.const 1 local.get $shift i64.extend_i32_u i64.shl call $times
   local.get $exp local.get $shift i32.add local.set $exp
  else
   i64.const 1 local.get $shift i64.extend_i32_u i64.shl call $scale
   local.get $exp local.get $shift i32.sub local.set $exp
  end br 0
 end end
 block loop
  global.get $Tmp global.get $S i32.const 512 memory.copy
  global.get $Tmp i64.const 10 call $times
  global.get $Tmp global.get $R call $compare i32.const 0 i32.gt_s br_if 1
  global.get $S global.get $Tmp i32.const 512 memory.copy
  local.get $power i32.const 1 i32.add local.set $power br 0
 end end
 block loop
  global.get $R global.get $S call $compare i32.const 0 i32.ge_s br_if 1
  i64.const 10 call $scale
  local.get $power i32.const 1 i32.sub local.set $power br 0
 end end
 block $done loop $next
  i32.const 0 local.set $digit
  block loop
   global.get $R global.get $S call $compare i32.const 0 i32.lt_s br_if 1
   global.get $R global.get $S call $minus
   local.get $digit i32.const 1 i32.add local.set $digit br 0
  end end
  global.get $Tmp global.get $S i32.const 512 memory.copy
  global.get $Tmp global.get $R call $minus
  global.get $R global.get $Lo call $compare local.get $odd i32.add i32.const 0 i32.le_s local.set $low
  global.get $Tmp global.get $Hi call $compare local.get $odd i32.add i32.const 0 i32.le_s local.set $high
  local.get $high if
   global.get $R global.get $Tmp call $compare local.set $shift
   local.get $low i32.eqz local.get $shift i32.const 0 i32.gt_s i32.or
   local.get $shift i32.eqz local.get $digit i32.const 1 i32.and i32.and i32.or if
    local.get $digit i32.const 1 i32.add local.set $digit
    block loop
     local.get $digit i32.const 10 i32.ne br_if 1
     local.get $n i32.eqz if
      local.get $power i32.const 1 i32.add local.set $power
      i32.const 1 local.set $digit br 2
     end
     global.get $digits local.get $n i32.const 1 i32.sub local.tee $n i32.add i32.load8_u i32.const 47 i32.sub local.set $digit br 0
    end end
   end
  end
  global.get $digits local.get $n i32.add local.get $digit i32.const 48 i32.add i32.store8
  local.get $n i32.const 1 i32.add local.set $n
  local.get $low local.get $high i32.or br_if $done
  i64.const 10 call $scale br $next
 end end local.get $n local.get $power)
(func $put_digit (param $p i32) (param $ch i32) (result i32)
 local.get $p local.get $ch i32.store8 local.get $p i32.const 1 i32.add)
(func $decimal (param $v f64) (param $single i32) (result i32)
 (local $m i64) (local $exp i32) (local $prec i32) (local $n i32) (local $out i32) (local $p i32)
 (local $i i32) (local $power i32) (local $sci i32) (local $point i32) (local $tail i32)
 local.get $v local.get $v f64.ne if i32.const 100 return end
 local.get $v f64.abs f64.const inf f64.eq if
   i32.const 114 i32.const 107 local.get $v f64.const 0 f64.lt select return end
 ;; Klassic writes integral values in the fixed range exactly, even for Float.
 local.get $single local.get $v f64.abs f64.const 1e16 f64.ge
 local.get $v local.get $v f64.trunc f64.ne i32.or i32.and if
  local.get $v f32.demote_f64 f32.abs i32.reinterpret_f32 i64.extend_i32_u local.set $m
  i32.const 23 local.set $prec
 else local.get $v f64.abs i64.reinterpret_f64 local.set $m i32.const 52 local.set $prec end
 local.get $m local.get $prec i64.extend_i32_u i64.shr_u i32.wrap_i64 local.set $exp
 local.get $m i64.const 1 local.get $prec i64.extend_i32_u i64.shl i64.const 1 i64.sub i64.and local.set $m
 local.get $exp if local.get $m i64.const 1 local.get $prec i64.extend_i32_u i64.shl i64.or local.set $m end
 local.get $m local.get $exp local.get $prec call $places local.set $power local.set $n
 i32.const 40 call $alloc local.tee $out i32.const 4 i32.add local.set $p
 local.get $v i64.reinterpret_f64 i64.const 0 i64.lt_s if local.get $p i32.const 45 call $put_digit local.set $p end
 local.get $power i32.const 4 i32.add i32.const 20 i32.ge_u local.set $sci
 i32.const 1 local.get $power i32.const 1 i32.add local.get $sci select local.set $point
 local.get $point i32.const 0 i32.le_s if local.get $point i32.const 1 i32.sub local.set $i end
 loop
  local.get $i local.get $point i32.eq if local.get $p i32.const 46 call $put_digit local.set $p end
  local.get $p local.get $i local.get $n i32.lt_u if (result i32)
    global.get $digits local.get $i i32.add i32.load8_u
  else i32.const 48 end call $put_digit local.set $p
  local.get $i i32.const 1 i32.add local.tee $i local.get $n i32.lt_s
  local.get $i local.get $point i32.le_s i32.or br_if 0
 end
 local.get $sci if
  local.get $p i32.const 101 call $put_digit local.set $p
  local.get $power i64.extend_i32_s i32.const 1 call $integer local.set $tail
  local.get $p local.get $tail i32.const 4 i32.add local.get $tail i32.load memory.copy
  local.get $p local.get $tail i32.load i32.add local.set $p
 end
 local.get $out local.get $p local.get $out i32.sub i32.const 4 i32.sub i32.store local.get $out)

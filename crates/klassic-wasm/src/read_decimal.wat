;; Decimal -> binary using the same scratch integers as the formatter.
;; Keep 780 significant digits, beyond the longest binary64 midpoint's
;; decimal significand. A non-zero discarded tail breaks exact ties.
(func $accumulate (param $d i32) (local $p i32) (local $carry i64)
 global.get $R i64.const 10 call $times
 global.get $R local.set $p local.get $d i64.extend_i32_u local.set $carry
 loop
  local.get $p local.get $p i64.load32_u local.get $carry i64.add local.tee $carry i64.store32
  local.get $p i32.const 4 i32.add local.set $p
  local.get $carry i64.const 32 i64.shr_u local.tee $carry i64.eqz i32.eqz br_if 0
 end)
(func $binary64 (param $count i32) (param $scale i32) (param $sticky i32) (result f64)
 (local $e i32) (local $bits i64) (local $n i32) (local $cmp i32)
 local.get $count i32.eqz if f64.const 0 return end
 local.get $scale local.get $count i32.add i32.const 309 i32.gt_s if f64.const inf return end
 local.get $scale local.get $count i32.add i32.const -323 i32.lt_s if f64.const 0 return end
 global.get $S i32.const 1 i32.store
 block loop
  local.get $scale i32.eqz br_if 1
  local.get $scale i32.const 0 i32.lt_s if
   global.get $S i64.const 10 call $times
   local.get $scale i32.const 1 i32.add local.set $scale
  else
   global.get $R i64.const 10 call $times
   local.get $scale i32.const 1 i32.sub local.set $scale
  end br 0
 end end
 block loop
  global.get $R global.get $S call $compare i32.const 0 i32.ge_s br_if 1
  local.get $e i32.const -1022 i32.eq br_if 1
  global.get $R i64.const 2 call $times local.get $e i32.const 1 i32.sub local.set $e br 0
 end end
 block loop
  global.get $Tmp global.get $S i32.const 512 memory.copy
  global.get $Tmp i64.const 2 call $times
  global.get $Tmp global.get $R call $compare i32.const 0 i32.gt_s br_if 1
  global.get $S global.get $Tmp i32.const 512 memory.copy
  local.get $e i32.const 1 i32.add local.tee $e i32.const 1023 i32.gt_s if f64.const inf return end br 0
 end end
 i32.const 53 local.set $n
 loop
  local.get $bits i64.const 1 i64.shl local.set $bits
  global.get $R global.get $S call $compare i32.const 0 i32.ge_s if
   global.get $R global.get $S call $minus local.get $bits i64.const 1 i64.or local.set $bits
  end
  global.get $R i64.const 2 call $times
  local.get $n i32.const 1 i32.sub local.tee $n br_if 0
 end
 global.get $R global.get $S call $compare local.tee $cmp i32.const 0 i32.gt_s
 local.get $cmp i32.eqz local.get $bits i32.wrap_i64 i32.const 1 i32.and local.get $sticky i32.or i32.and i32.or
 if local.get $bits i64.const 1 i64.add local.set $bits end
 local.get $e i32.const 1022 i32.add i64.extend_i32_u i64.const 52 i64.shl local.get $bits i64.add f64.reinterpret_i64)
(data (i32.const 122) "\03\00\00\00inf\08\00\00\00infinity\03\00\00\00nan")
(func $read_real (param $s i64) (param $test i32) (result i64)
 (local $p i32) (local $end i32) (local $negative i32) (local $d i32) (local $count i32)
 (local $dot i32) (local $seen i32) (local $scale i32) (local $sticky i32)
 (local $power i32) (local $minus i32) (local $value f64) (local $token i64)
 local.get $s call $trim i32.wrap_i64 local.tee $p i32.load local.get $p i32.const 4 i32.add local.tee $p i32.add local.set $end
 global.get $R i32.const 0 i32.const 1024 memory.fill
 block $bad block $ok
  local.get $p local.get $end i32.eq br_if $bad
  local.get $p i32.load8_u i32.const 45 i32.eq local.tee $negative
  local.get $p i32.load8_u i32.const 43 i32.eq i32.or if
   local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.eq br_if $bad
  end
  local.get $p i32.load8_u i32.const 32 i32.or i32.const 97 i32.ge_u if
   local.get $p local.get $end local.get $p i32.sub call $slice_bytes call $lower local.tee $token
   i32.const 122 call $string call $equal local.get $token i32.const 129 call $string call $equal i32.or
   if f64.const inf local.set $value br $ok end
   local.get $token i32.const 141 call $string call $equal if f64.const nan local.set $value br $ok end br $bad
  end
  block $fraction loop
   local.get $p local.get $end i32.ge_u br_if $fraction
   local.get $p i32.load8_u local.tee $d i32.const 46 i32.eq if
     local.get $dot br_if $bad i32.const 1 local.set $dot
   else
    local.get $d i32.const 48 i32.sub local.tee $d i32.const 9 i32.gt_u br_if $fraction
    i32.const 1 local.set $seen
    local.get $scale local.get $dot i32.sub local.set $scale
    local.get $count local.get $d i32.or if
     local.get $count i32.const 780 i32.lt_u if
      local.get $d call $accumulate local.get $count i32.const 1 i32.add local.set $count
     else
      local.get $d if i32.const 1 local.set $sticky end
      local.get $scale i32.const 1 i32.add local.set $scale
     end
    end
   end local.get $p i32.const 1 i32.add local.set $p br 0
  end end
  local.get $seen i32.eqz br_if $bad
  local.get $p local.get $end i32.lt_u if
   local.get $p i32.load8_u i32.const 32 i32.or i32.const 101 i32.ne br_if $bad
   local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.eq br_if $bad
   local.get $p i32.load8_u i32.const 45 i32.eq local.tee $minus
   local.get $p i32.load8_u i32.const 43 i32.eq i32.or if
    local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.eq br_if $bad
   end
   loop
    local.get $p i32.load8_u i32.const 48 i32.sub local.tee $d i32.const 9 i32.gt_u br_if $bad
    local.get $power i32.const 10000000 i32.lt_u if
     local.get $power i32.const 10 i32.mul local.get $d i32.add local.set $power end
    local.get $p i32.const 1 i32.add local.tee $p local.get $end i32.lt_u br_if 0
   end
   local.get $scale i32.const 0 local.get $power i32.sub local.get $power local.get $minus select i32.add local.set $scale
  end
  local.get $test i32.eqz if local.get $count local.get $scale local.get $sticky call $binary64 local.set $value end
 end
 local.get $test if i32.const 1 call $bool return end
 local.get $value f64.neg local.get $value local.get $negative select call $float return
 end
 local.get $test if i32.const 0 call $bool return end
 local.get $s i32.const 2 call $parse_error unreachable)

;; Byte ranges are internal. The public substring and position APIs count
;; Unicode scalar values. ASCII case folding matches the native runtime.
(func $slice_bytes (param $p i32) (param $n i32) (result i64) (local $out i32)
 local.get $n i32.const 4 i32.add call $alloc local.tee $out local.get $n i32.store
 local.get $out i32.const 4 i32.add local.get $p local.get $n memory.copy local.get $out call $string)
(func $offset (param $s i32) (param $count i64) (result i32) (local $i i32) (local $n i32)
 local.get $s i32.load local.set $n
 block loop
  local.get $count i64.const 0 i64.le_s local.get $i local.get $n i32.ge_u i32.or br_if 1
  local.get $s i32.const 4 i32.add local.get $i i32.add local.get $n local.get $i i32.sub
  call $step local.get $i i32.add local.set $i
  local.get $count i64.const 1 i64.sub local.set $count br 0
 end end local.get $i)
(func $substring (param $s i64) (param $a i64) (param $b i64) (result i64) (local $p i32)
 local.get $s i32.wrap_i64 local.get $a call $offset local.set $p
 local.get $s i32.wrap_i64 i32.const 4 i32.add local.get $p i32.add
 local.get $s i32.wrap_i64 local.get $a local.get $b local.get $a local.get $b i64.gt_s select
 call $offset local.get $p i32.sub call $slice_bytes)
(func $case (param $s i64) (param $base i32) (result i64) (local $p i32) (local $n i32) (local $c i32)
 local.get $s i32.wrap_i64 i32.const 4 i32.add local.get $s i32.wrap_i64 i32.load local.tee $n
 call $slice_bytes local.tee $s i32.wrap_i64 local.set $p
 block loop
  local.get $n i32.eqz br_if 1
  local.get $p local.get $n i32.add i32.load8_u offset=3 local.tee $c local.get $base i32.sub i32.const 26 i32.lt_u if
   local.get $p local.get $n i32.add local.get $c i32.const 32 i32.xor i32.store8 offset=3 end
  local.get $n i32.const 1 i32.sub local.set $n br 0
 end end local.get $s)
(func $upper (param i64) (result i64) local.get 0 i32.const 97 call $case)
(func $lower (param i64) (result i64) local.get 0 i32.const 65 call $case)
(func $trim (param $s i64) (result i64) (local $p i32) (local $n i32)
 local.get $s i32.wrap_i64 local.tee $p i32.load local.set $n
 local.get $p i32.const 4 i32.add local.set $p
 block loop
  local.get $n i32.eqz br_if 1
  local.get $p i32.load8_u call $space i32.eqz br_if 1
  local.get $n i32.const 1 i32.sub local.set $n local.get $p i32.const 1 i32.add local.set $p br 0
 end end
 block loop
  local.get $n i32.eqz br_if 1
  local.get $p local.get $n i32.add i32.const 1 i32.sub i32.load8_u call $space i32.eqz br_if 1
  local.get $n i32.const 1 i32.sub local.set $n br 0
 end end local.get $p local.get $n call $slice_bytes)
(func $at (param $s i32) (param $i i32) (param $t i32) (result i32) (local $j i32)
 local.get $i local.get $s i32.load i32.gt_u if i32.const 0 return end
 local.get $s i32.load local.get $i i32.sub local.get $t i32.load local.tee $j i32.lt_u if i32.const 0 return end
 block loop
  local.get $j i32.eqz br_if 1
  local.get $s local.get $i i32.add local.get $j i32.add i32.load8_u offset=3
  local.get $t local.get $j i32.add i32.load8_u offset=3 i32.ne if i32.const 0 return end
  local.get $j i32.const 1 i32.sub local.set $j br 0
 end end i32.const 1)
;; Resume consecutive scalar-index searches without re-decoding the prefix.
(global $cursor_text (mut i64) (i64.const 0))
(global $cursor_char (mut i64) (i64.const 0))
(global $cursor_byte (mut i32) (i32.const 0))
(func $find (param i64 i64 i32) (result i64)
 local.get 0 local.get 1 local.get 2 i64.const 0 call $scan)
(func $find_from (param i64 i64 i64) (result i64)
 local.get 0 local.get 1 i32.const 0 local.get 2 call $scan)
(func $scan (param $s i64) (param $t i64) (param $last i32) (param $start i64) (result i64)
 (local $p i32) (local $n i32) (local $i i32) (local $k i64) (local $result i64)
 local.get $s call $tag i32.const 2 i32.ne if
   local.get $s call $vector local.set $s
   block loop
    local.get $k local.get $s call $length i64.ge_u br_if 1
    local.get $s local.get $k call $item local.get $t call $equal if local.get $k return end
    local.get $k i64.const 1 i64.add local.set $k br 0
   end end i64.const -1 return
 end
 local.get $s i32.wrap_i64 local.tee $p i32.load local.set $n
 i64.const -1 local.set $result
 local.get $s global.get $cursor_text i64.eq local.get $start global.get $cursor_char i64.ge_s i32.and if
  global.get $cursor_char local.set $k global.get $cursor_byte local.set $i
 end
 block loop
  local.get $k local.get $start i64.ge_s if
   local.get $p local.get $i local.get $t i32.wrap_i64 call $at if
    local.get $s global.set $cursor_text local.get $k global.set $cursor_char local.get $i global.set $cursor_byte
    local.get $k local.set $result local.get $last i32.eqz br_if 3
   end
  end
  local.get $i local.get $n i32.ge_u br_if 1
  local.get $p local.get $i i32.add i32.const 4 i32.add local.get $n local.get $i i32.sub call $step local.get $i i32.add local.set $i
  local.get $k i64.const 1 i64.add local.set $k br 0
 end end local.get $result)
(func $contains (param $s i64) (param $t i64) (result i64)
 local.get $s call $tag i32.const 2 i32.eq if
   local.get $s local.get $t i32.const 0 call $find i64.const -1 i64.ne call $bool return end
 local.get $s call $vector local.get $t call $member call $bool)
(func $begins (param $s i64) (param $t i64) (result i64)
 local.get $s i32.wrap_i64 i32.const 0 local.get $t i32.wrap_i64 call $at call $bool)
(func $ends (param $s i64) (param $t i64) (result i64)
 local.get $s i32.wrap_i64 local.get $s i32.wrap_i64 i32.load local.get $t i32.wrap_i64 i32.load i32.sub
 local.get $t i32.wrap_i64 call $at call $bool)
(func $repeat (param $s i64) (param $count i64) (result i64) (local $n i32) (local $out i32) (local $len i32)
 local.get $count i64.const 0 i64.lt_s if unreachable end
 local.get $s i32.wrap_i64 i32.load local.tee $n i64.extend_i32_u local.get $count i64.mul call $checked i32.wrap_i64 local.set $len
 local.get $len i32.const 4 i32.add call $alloc local.tee $out local.get $len i32.store
 block loop
  local.get $len i32.eqz br_if 1
  local.get $out local.get $len local.get $n i32.sub local.tee $len i32.add i32.const 4 i32.add
  local.get $s i32.wrap_i64 i32.const 4 i32.add local.get $n memory.copy br 0
 end end local.get $out call $string)
(func $split (param $s i64) (param $sep i64) (param $limit i32) (result i64)
 (local $p i32) (local $n i32) (local $len i32) (local $i i32) (local $start i32) (local $out i64)
 local.get $s i32.wrap_i64 local.tee $p i32.load local.set $n
 local.get $sep i32.wrap_i64 i32.load local.tee $len i32.eqz if local.get $s call $chars return end
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
   local.get $i local.get $n i32.ge_u local.get $limit i32.eqz i32.or br_if 1
   local.get $p local.get $i local.get $sep i32.wrap_i64 call $at if
    local.get $out local.get $p local.get $start i32.add i32.const 4 i32.add local.get $i local.get $start i32.sub call $slice_bytes call $push
    local.get $i local.get $len i32.add local.tee $i local.set $start
    local.get $limit i32.const 1 i32.sub local.set $limit
   else local.get $i i32.const 1 i32.add local.set $i end br 0
 end end
 local.get $out local.get $p local.get $start i32.add i32.const 4 i32.add local.get $n local.get $start i32.sub call $slice_bytes call $push
 local.get $out call $vector)
;; Like the native builtin, replaceAll recognizes one nonliteral pattern.
(func $replace_digits (param $s i64) (param $new i64) (result i64)
 (local $out i64) (local $i i64) (local $char i64) (local $xs i64)
 local.get $s call $chars local.set $xs
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
   local.get $i local.get $xs call $length i64.ge_u br_if 1
   local.get $xs local.get $i call $item local.set $char
   local.get $out local.get $new local.get $char
   local.get $char i32.wrap_i64 i32.load8_u offset=4 i32.const 48 i32.sub i32.const 10 i32.lt_u
   select call $push
   local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out call $vector i32.const 4 call $alloc call $string call $join)
(func $replace (param $s i64) (param $old i64) (param $new i64) (param $limit i32) (result i64)
 local.get $old i32.wrap_i64 i32.load i32.eqz if
   local.get $limit i32.const 1 i32.eq local.get $s i32.wrap_i64 i32.load i32.eqz i32.or
   if local.get $new local.get $s call $add return end
   local.get $new local.get $s call $chars local.get $new call $join call $add local.get $new call $add return
 end local.get $s local.get $old local.get $limit call $split local.get $new call $join)
(func $reverse (param $x i64) (result i64) (local $xs i64) (local $i i64) (local $out i64)
 local.get $x call $chars local.tee $xs call $length local.set $i
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop local.get $i i64.eqz br_if 1
  local.get $out local.get $xs local.get $i i64.const 1 i64.sub local.tee $i call $item call $push br 0
 end end local.get $out call $vector local.set $out
 local.get $x call $tag i32.const 2 i32.eq if local.get $out i32.const 4 call $alloc call $string call $join return end
 local.get $x call $tag i32.const 9 i32.eq if
  local.get $x i32.wrap_i64 local.get $out i64.store
  local.get $x i32.wrap_i64 local.get $out call $length i32.wrap_i64 i32.store offset=8
  i64.const 12884901888 return end local.get $out)

(func $byte_at (param $s i64) (param $i i64) (result i64)
 local.get $i local.get $s i32.wrap_i64 i64.load32_u i64.ge_u if unreachable end
 local.get $s i32.wrap_i64 local.get $i i32.wrap_i64 i32.add i64.load8_u offset=4)
(func $byte_slice (param $s i64) (param $a i64) (param $b i64) (result i64)
 local.get $b local.get $s i32.wrap_i64 i64.load32_u i64.gt_u
 local.get $a local.get $b i64.gt_u i32.or if unreachable end
 local.get $s i32.wrap_i64 local.get $a i32.wrap_i64 i32.add i32.const 4 i32.add
 local.get $b local.get $a i64.sub i32.wrap_i64 call $slice_bytes)
(func $utf8 (param $word i64) (result i64)
 (local $c i32) (local $n i32) (local $p i32) (local $i i32) (local $prefix i32)
 local.get $word i32.wrap_i64 local.tee $c i32.const 1114111 i32.gt_u
 local.get $c i32.const 55296 i32.sub i32.const 2048 i32.lt_u i32.or if i32.const 65533 local.set $c end
 i32.const 1 local.get $c i32.const 128 i32.ge_u i32.add
 local.get $c i32.const 2048 i32.ge_u i32.add local.get $c i32.const 65536 i32.ge_u i32.add local.set $n
 i32.const 8 call $alloc local.tee $p local.get $n i32.store
 local.get $n i32.const 1 i32.sub local.set $i
 block loop local.get $i i32.eqz br_if 1
  local.get $p local.get $i i32.add local.get $c i32.const 63 i32.and i32.const 128 i32.or i32.store8 offset=4
  local.get $c i32.const 6 i32.shr_u local.set $c
  local.get $i i32.const 1 i32.sub local.set $i br 0
 end end
 local.get $n i32.const 1 i32.gt_u if
  i32.const 255 i32.const 8 local.get $n i32.sub i32.shl local.set $prefix end
 local.get $p local.get $c local.get $prefix i32.or i32.store8 offset=4 local.get $p call $string)
(func $code_point (param $s i64) (result i64) (local $n i32) (local $c i32) (local $p i32)
 local.get $s i32.wrap_i64 local.tee $p i32.load i32.eqz if unreachable end
 local.get $p i32.const 4 i32.add local.get $p i32.load call $step local.set $n
 local.get $p i32.load8_u offset=4 local.set $c
 local.get $n i32.const 1 i32.gt_u if
  local.get $c i32.const 127 local.get $n i32.shr_u i32.and local.set $c end
 block loop local.get $n i32.const 1 i32.le_u br_if 1
  local.get $c i32.const 6 i32.shl local.get $p i32.const 1 i32.add local.tee $p
  i32.load8_u offset=4 i32.const 63 i32.and i32.or local.set $c
  local.get $n i32.const 1 i32.sub local.set $n br 0
 end end local.get $c i64.extend_i32_u)

(func $raw_string (param $word i64) (param $n i64) (result i64) (local $p i32)
 local.get $n i64.const 8 i64.gt_u if unreachable end
 i32.const 12 call $alloc local.tee $p local.get $n i64.store32
 local.get $p local.get $word call $word i64.store offset=4 local.get $p call $string)
(func $double_or (param $s i64) (param $default i64) (result i64)
 local.get $s i32.const 1 call $read_real i32.wrap_i64 if
  local.get $s i32.const 0 call $read_real return end local.get $default)
(func $int_or (param $s i64) (param $default i64) (result i64)
 local.get $s i32.const 0 i32.const 1 call $read_int i32.wrap_i64 if
  local.get $s i32.const 0 i32.const 0 call $read_int return end local.get $default)

;; Diagnostic strings are quoted, escaped and limited to 60 scalars.
(func $quoted (param $s i64) (result i64) (local $n i32) (local $p i32)
 (local $out i32) (local $to i32) (local $i i32) (local $c i32) (local $w i32)
 local.get $s i32.wrap_i64 local.tee $p i32.load local.set $n
 local.get $p i32.const 4 i32.add local.set $p
 i32.const 256 call $alloc local.tee $out i32.const 34 i32.store8 offset=4
 local.get $out i32.const 5 i32.add local.set $to
 block loop
  local.get $n i32.eqz br_if 1
  local.get $i i32.const 60 i32.eq if
   local.get $to i32.const 3026478 i32.store
   local.get $to i32.const 3 i32.add local.set $to br 2
  end
  local.get $p local.get $n call $step local.set $w
  local.get $p i32.load8_u local.tee $c i32.const 34 i32.eq
  local.get $c i32.const 92 i32.eq i32.or
  local.get $c i32.const 10 i32.eq i32.or
  local.get $c i32.const 13 i32.eq i32.or
  local.get $c i32.const 9 i32.eq i32.or if
   local.get $to i32.const 92 i32.store8
   local.get $to i32.const 1 i32.add local.tee $to
   i32.const 110 i32.const 114 i32.const 116 local.get $c
   local.get $c i32.const 9 i32.eq select local.get $c i32.const 13 i32.eq select
   local.get $c i32.const 10 i32.eq select i32.store8
  else local.get $to local.get $p local.get $w memory.copy end
  local.get $to local.get $w i32.add local.set $to
  local.get $p local.get $w i32.add local.set $p
  local.get $n local.get $w i32.sub local.set $n
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end
 local.get $to i32.const 34 i32.store8
 local.get $out local.get $to local.get $out i32.sub i32.const 3 i32.sub i32.store
 local.get $out call $string)

;; UTF-8 byte order agrees with Unicode scalar order for valid text.
;; Tuples compare the first pair of unequal fields.
(func $ordering (param $a i64) (param $b i64) (result i32)
 (local $i i32) (local $n i32) (local $m i32) (local $x i64) (local $y i64)
 local.get $a call $tag i32.const 6 i32.eq if
  local.get $a call $length i32.wrap_i64 local.set $n
  block loop
   local.get $i local.get $n i32.ge_u br_if 1
   local.get $a local.get $i i64.extend_i32_u call $item local.tee $x
   local.get $b local.get $i i64.extend_i32_u call $item local.tee $y call $equal i32.eqz if
    i32.const -1 i32.const 1 local.get $x local.get $y call $lt i32.wrap_i64 select return
   end
   local.get $i i32.const 1 i32.add local.set $i br 0
  end end i32.const 0 return
 end
 local.get $a i32.wrap_i64 i32.load local.set $n
 local.get $b i32.wrap_i64 i32.load local.set $m
 block loop
  local.get $i local.get $n i32.ge_u local.get $i local.get $m i32.ge_u i32.or br_if 1
  local.get $a i32.wrap_i64 local.get $i i32.add i32.load8_u offset=4
  local.get $b i32.wrap_i64 local.get $i i32.add i32.load8_u offset=4 i32.sub local.tee $n
  if local.get $n return end
  local.get $a i32.wrap_i64 i32.load local.set $n
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $n local.get $m i32.sub)

(func $copy_bytes (param $dst i64) (param $src i64) (param $offset i64) (result i64)
 (local $n i64)
 local.get $dst call $vector local.tee $dst call $length local.set $n
 local.get $src call $vector local.set $src
 local.get $offset local.get $src call $length i64.gt_u
 local.get $n local.get $src call $length local.get $offset i64.sub i64.gt_u i32.or if unreachable end
 local.get $dst i32.wrap_i64 i32.const 8 i32.add
 local.get $src i32.wrap_i64 i32.const 8 i32.add local.get $offset i32.wrap_i64 i32.const 8 i32.mul i32.add
 local.get $n i32.wrap_i64 i32.const 8 i32.mul memory.copy
 i64.const 12884901888)
(func $put_text (param $bytes i64) (param $text i64) (result i64)
 (local $i i64) (local $n i64)
 local.get $text i32.wrap_i64 i64.load32_u local.set $n
 block loop
  local.get $i local.get $n i64.ge_u br_if 1
  local.get $bytes local.get $i local.get $text local.get $i call $byte_at call $array_set
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end i64.const 12884901888)
(func $byte_text (param $bytes i64) (param $offset i64) (param $n i64) (result i64)
 (local $i i64) (local $p i32)
 local.get $bytes call $vector local.set $bytes
 local.get $offset local.get $bytes call $length i64.gt_u
 local.get $n local.get $bytes call $length local.get $offset i64.sub i64.gt_u i32.or if unreachable end
 local.get $n i32.wrap_i64 i32.const 4 i32.add call $alloc local.tee $p local.get $n i64.store32
 block loop
  local.get $i local.get $n i64.ge_u br_if 1
  local.get $p local.get $i i32.wrap_i64 i32.add
  local.get $bytes local.get $i local.get $offset i64.add call $item i64.store8 offset=4
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $p call $string)

(func $byte_find (param $s i64) (param $needle i64) (param $last i32) (result i64)
 (local $p i32) (local $i i32) (local $result i64)
 local.get $s i32.wrap_i64 local.set $p
 i64.const -1 local.set $result
 block loop
  local.get $p local.get $i local.get $needle i32.wrap_i64 call $at if
   local.get $i i64.extend_i32_u local.set $result local.get $last i32.eqz br_if 2
  end
  local.get $i local.get $p i32.load i32.ge_u br_if 1
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $result)

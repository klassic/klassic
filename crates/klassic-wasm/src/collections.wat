;; Lists are immutable flat vectors. An array owns a resizable vector.
(func $range_onto (param $from i64) (param $to i64) (param $tail i64) (result i64)
 (local $n i32) (local $out i64) (local $p i32)
 local.get $from local.get $to i64.ge_s if local.get $tail return end
 local.get $to local.get $from i64.sub local.get $tail call $length i64.add i64.const 134217727 i64.gt_u if unreachable end
 i32.const 0 local.get $to local.get $from i64.sub i32.wrap_i64 local.tee $n
 local.get $tail call $length i32.wrap_i64 i32.add call $new local.tee $out i32.wrap_i64 i32.const 8 i32.add local.set $p
 loop
  local.get $p local.get $from i64.store
  local.get $p i32.const 8 i32.add local.set $p
  local.get $from i64.const 1 i64.add local.tee $from local.get $to i64.lt_s br_if 0
 end
 local.get $p local.get $tail i32.wrap_i64 i32.const 8 i32.add
 local.get $tail call $length i32.wrap_i64 i32.const 8 i32.mul memory.copy local.get $out)
(func $cons (param $value i64) (param $list i64) (result i64)
 (local $n i32) (local $out i64)
 i32.const 0 local.get $list call $length i32.wrap_i64 local.tee $n i32.const 1 i32.add
 call $new local.tee $out i32.wrap_i64 local.get $value i64.store offset=8
 local.get $out i32.wrap_i64 i32.const 16 i32.add local.get $list i32.wrap_i64 i32.const 8 i32.add
 local.get $n i32.const 8 i32.mul memory.copy local.get $out)
(func $concat (param $x i64) (param $y i64) (result i64)
 (local $n i32) (local $m i32) (local $out i64)
 i32.const 0 local.get $x call $length i32.wrap_i64 local.tee $n
 local.get $y call $length i32.wrap_i64 local.tee $m i32.add call $new local.set $out
 local.get $out i32.wrap_i64 i32.const 8 i32.add local.get $x i32.wrap_i64 i32.const 8 i32.add
 local.get $n i32.const 8 i32.mul memory.copy
 local.get $out i32.wrap_i64 i32.const 8 i32.add local.get $n i32.const 8 i32.mul i32.add
 local.get $y i32.wrap_i64 i32.const 8 i32.add local.get $m i32.const 8 i32.mul memory.copy
 local.get $out)
(func $vector (param $v i64) (result i64)
 local.get $v call $tag i32.const 9 i32.eq
 if local.get $v i32.wrap_i64 i64.load return end local.get $v)
(func $copy (param $v i64) (param $extra i32) (result i64)
 (local $n i32) (local $out i64)
 i32.const 0 local.get $v call $length i32.wrap_i64 local.tee $n local.get $extra i32.add
 call $new local.tee $out i32.wrap_i64 local.get $v i32.wrap_i64
 local.get $n i32.const 8 i32.mul i32.const 8 i32.add memory.copy local.get $out)
(func $array_from (param $v i64) (result i64) (local $p i32)
 i32.const 16 call $alloc local.tee $p local.get $v i32.const 0 call $copy i64.store
 local.get $p i32.const 0 i32.store offset=12
 local.get $p local.get $v call $length i32.wrap_i64 i32.store offset=8
 local.get $p i64.extend_i32_u i64.const 38654705664 i64.or)
(func $array_new (param $n i64) (param $value i64) (result i64)
 (local $v i64) (local $i i32)
 local.get $n i64.const 0 i64.lt_s if call $negative_size end
 local.get $n i64.const 134217727 i64.gt_u if unreachable end
 i32.const 0 local.get $n i32.wrap_i64 call $new local.set $v
 block loop
   local.get $i local.get $n i32.wrap_i64 i32.ge_u br_if 1
   local.get $v i32.wrap_i64 local.get $i i32.const 8 i32.mul i32.add local.get $value i64.store offset=8
   local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $v call $array_from)
(func $array_set (param $a i64) (param $i i64) (param $value i64)
 local.get $i local.get $a call $vector call $length i32.const 9 call $bounds
 local.get $a call $vector i32.wrap_i64 local.get $i i32.wrap_i64 i32.const 8 i32.mul i32.add
 local.get $value i64.store offset=8)
(func $resize_revision (param $a i64) (local $n i32)
 local.get $a i32.wrap_i64 i32.load offset=12 i32.const 1 i32.add local.tee $n
 i32.eqz if unreachable end
 local.get $a i32.wrap_i64 local.get $n i32.store offset=12)
(func $push (param $a i64) (param $value i64) (local $n i32) (local $v i64)
 local.get $a call $vector local.tee $v call $length i32.wrap_i64 local.tee $n
 local.get $a i32.wrap_i64 i32.load offset=8 i32.eq if
   local.get $n i32.const 67108863 i32.gt_u if unreachable end
   local.get $a i32.wrap_i64 local.get $v local.get $n i32.const 4 i32.add call $copy local.tee $v i64.store
   local.get $a i32.wrap_i64 local.get $n i32.const 2 i32.mul i32.const 4 i32.add i32.store offset=8
 end
 local.get $a call $resize_revision
 local.get $v i32.wrap_i64 local.get $n i32.const 1 i32.add i32.store offset=4
 local.get $a local.get $n i64.extend_i32_u local.get $value call $array_set)
(func $pop (param $a i64) (result i64) (local $n i64) (local $v i64)
 local.get $a call $vector local.tee $v call $length i64.const 1 i64.sub local.set $n
 local.get $n i64.const 0 i64.lt_s if call $empty_array end
 local.get $a call $resize_revision
 local.get $v local.get $n call $item
 local.get $v i32.wrap_i64 local.get $n i32.wrap_i64 i32.store offset=4)
;; A cursor advances by one Unicode scalar. Ill-formed single bytes are
;; retained as individual one-byte strings.
(func $step (param $p i32) (param $left i32) (result i32) (local $c i32) (local $n i32)
 local.get $p i32.load8_u local.tee $c i32.const 194 i32.lt_u if i32.const 1 return end
 local.get $c i32.const 245 i32.ge_u if i32.const 1 return end
 i32.const 2 local.get $c i32.const 224 i32.ge_u i32.add
 local.get $c i32.const 240 i32.ge_u i32.add local.tee $n local.get $left i32.gt_u if i32.const 1 return end
 local.get $n)
(global $last_text (mut i64) (i64.const 0))
(global $last_chars (mut i64) (i64.const 0))
(func $chars (param $s i64) (result i64)
 (local $p i32) (local $left i32) (local $n i32) (local $out i64) (local $c i32)
 local.get $s call $tag i32.const 2 i32.ne if local.get $s call $vector return end
 local.get $s global.get $last_text i64.eq if global.get $last_chars return end
 local.get $s i32.wrap_i64 local.tee $p i32.load local.set $left
 local.get $p i32.const 4 i32.add local.set $p
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
   local.get $left i32.eqz br_if 1
   local.get $p local.get $left call $step local.tee $n i32.const 4 i32.add call $alloc local.tee $c
   local.get $n i32.store
   local.get $c i32.const 4 i32.add local.get $p local.get $n memory.copy
   local.get $out local.get $c call $string call $push
   local.get $p local.get $n i32.add local.set $p
   local.get $left local.get $n i32.sub local.set $left br 0
 end end local.get $s global.set $last_text
 local.get $out call $vector global.set $last_chars global.get $last_chars)
(func $array_get (param i64 i64) (result i64)
 local.get 0 call $tag i32.const 10 i32.eq if
  local.get 0 local.get 1 i64.const 17179869184 call $get_or return end
 local.get 0 call $chars local.get 1 local.get 0 call $tag call $checked_item)
(func $checked_item (param i64 i64 i32) (result i64)
 local.get 1 local.get 0 call $length local.get 2 call $bounds
 local.get 0 local.get 1 call $item)

(func $apply (param $f i64) (param $x i64) (result i64)
 local.get $f call $tag i32.const 7 i32.eq if (result i64)
   local.get $f local.get $x local.get $f i32.wrap_i64 i32.load call_indirect (param i64 i64) (result i64)
 else local.get $x local.get $f i32.wrap_i64 call_indirect (param i64) (result i64) end)
(func $transform (param $xs i64) (param $f i64) (param $filter i32) (result i64)
 (local $i i64) (local $out i64) (local $x i64) (local $v i64) (local $array i32)
 local.get $xs call $tag i32.const 9 i32.eq local.set $array
 local.get $xs call $vector call $keep local.set $xs
 i64.const 0 i64.const 0 call $array_new call $keep local.set $out
 block loop
   local.get $i local.get $xs call $length i64.ge_u br_if 1
   local.get $f local.get $xs local.get $i call $item local.tee $x call $apply local.set $v
   local.get $filter if
     local.get $v i32.wrap_i64 if local.get $out local.get $x call $push end
   else local.get $out local.get $v call $push end
   local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out local.get $out call $vector local.get $array select)
(func $join (param $xs i64) (param $sep i64) (result i64)
 (local $i i64) (local $s i64)
 local.get $xs call $vector local.set $xs
 i32.const 4 call $alloc call $string local.set $s
 block loop
   local.get $i local.get $xs call $length i64.ge_u br_if 1
   local.get $i i64.eqz if else local.get $s local.get $sep call $add local.set $s end
   local.get $s local.get $xs local.get $i call $item call $add local.set $s
   local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $s)

(func $member (param $xs i64) (param $x i64) (result i32) (local $i i64)
 block loop
  local.get $i local.get $xs call $length i64.ge_u br_if 1
  local.get $xs local.get $i call $item local.get $x call $equal if i32.const 1 return end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end i32.const 0)
;; Use an open-addressed membership index for packed integer sequences.
;; Output order remains first occurrence. Other element types use $equal.
(func $integer_set (param $xs i64) (result i64)
 (local $mask i32) (local $table i32) (local $out i64) (local $i i64)
 (local $k i32) (local $p i32) (local $slot i32) (local $x i64) (local $n i32)
 local.get $xs call $length i32.wrap_i64 local.set $n
 i32.const 1 i32.const 33 local.get $n i32.clz i32.sub i32.shl i32.const 1 i32.sub local.set $mask
 local.get $mask i32.const 1 i32.add i32.const 4 i32.mul call $alloc local.set $table
 i32.const 0 local.get $n call $new local.set $out
 block loop
  local.get $i i32.wrap_i64 local.get $n i32.ge_u br_if 1
  local.get $xs local.get $i call $item local.tee $x local.get $x i32.wrap_i64 i64.extend_i32_s i64.ne if i64.const 0 return end
  local.get $x i32.wrap_i64 i32.const 2654435761 i32.mul local.set $slot
  block $seen loop
   local.get $table local.get $slot local.get $mask i32.and i32.const 4 i32.mul i32.add local.tee $p i32.load i32.eqz if
    local.get $out i32.wrap_i64 local.get $k i32.const 8 i32.mul i32.add local.get $x i64.store offset=8
    local.get $p local.get $k i32.const 1 i32.add local.tee $k i32.store br $seen end
   local.get $out local.get $p i64.load32_u i64.const 1 i64.sub call $item local.get $x i64.eq br_if $seen
   local.get $slot i32.const 1 i32.add local.set $slot br 0
  end end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end
 local.get $out i32.wrap_i64 local.get $k i32.store offset=4
 local.get $out i32.wrap_i64 i64.extend_i32_u i64.const 55834574848 i64.or)
(func $set (param $xs i64) (result i64) (local $out i64) (local $i i64) (local $x i64)
 local.get $xs call $length i64.const 64 i64.ge_u if
   local.get $xs call $integer_set local.tee $out i64.eqz i32.eqz if local.get $out return end end
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
   local.get $i local.get $xs call $length i64.ge_u br_if 1
   local.get $out call $vector local.get $xs local.get $i call $item call $check_key local.tee $x call $member i32.eqz
   if local.get $out local.get $x call $push end
   local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out call $vector i32.wrap_i64 i64.extend_i32_u i64.const 55834574848 i64.or)
(func $set_add (param $set i64) (param $x i64) (result i64) (local $out i64)
 local.get $set local.get $x call $check_key call $member if local.get $set return end
 local.get $set call $array_from local.tee $out local.get $x call $push
 local.get $out call $vector i32.wrap_i64 i64.extend_i32_u i64.const 55834574848 i64.or)
(func $fold (param $xs i64) (param $acc i64) (param $f i64) (result i64)
 (local $i i64) (local $x i64) (local $base i32)
 local.get $xs call $vector call $keep local.set $xs
 global.get $sp local.set $base
 block loop
  local.get $i local.get $xs call $length i64.ge_u br_if 1
  local.get $xs local.get $i call $item local.set $x
  local.get $f call $tag i32.const 7 i32.eq if (result i64)
   local.get $f local.get $acc local.get $x local.get $f i32.wrap_i64 i32.load call_indirect (param i64 i64 i64) (result i64)
  else local.get $acc local.get $x local.get $f i32.wrap_i64 call_indirect (param i64 i64) (result i64) end
  local.get $base global.set $sp call $keep local.set $acc
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $base global.set $sp local.get $acc)

(func $set_filter (param $s i64) (param $other i64) (param $present i32) (result i64)
 (local $out i64) (local $i i64) (local $x i64)
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
  local.get $i local.get $s call $length i64.ge_u br_if 1
  local.get $other local.get $s local.get $i call $item local.tee $x call $member local.get $present i32.eq if
    local.get $out local.get $x call $push end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out call $vector i32.wrap_i64 i64.extend_i32_u i64.const 55834574848 i64.or)
(func $set_remove (param $s i64) (param $value i64) (result i64)
 (local $out i64) (local $i i64) (local $x i64)
 i64.const 0 i64.const 0 call $array_new local.set $out
 block loop
  local.get $i local.get $s call $length i64.ge_u br_if 1
  local.get $s local.get $i call $item local.tee $x local.get $value call $equal i32.eqz if
    local.get $out local.get $x call $push end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out call $vector i32.wrap_i64 i64.extend_i32_u i64.const 55834574848 i64.or)

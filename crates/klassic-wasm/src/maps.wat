;; Map literals use interleaved, insertion-ordered key/value slots.
(func $map (param $n i32) (result i64) (local $p i32)
 i32.const 0 local.get $n i32.const 2 i32.mul call $new i32.wrap_i64 local.tee $p
 i32.const 0 i32.store offset=4
 local.get $p i64.extend_i32_u i64.const 42949672960 i64.or)
(func $lookup (param $m i64) (param $k i64) (result i32) (local $i i32) (local $p i32)
 block loop
  local.get $i local.get $m call $length i32.wrap_i64 i32.ge_u br_if 1
  local.get $m i32.wrap_i64 local.get $i i32.const 16 i32.mul i32.add local.tee $p
  i64.load offset=8 local.get $k call $equal if local.get $p return end
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end i32.const 0)
(func $insert (param $m i64) (param $k i64) (param $v i64) (local $p i32) (local $n i32)
 local.get $m local.get $k call $check_key call $lookup local.tee $p i32.eqz if
    local.get $m call $length i32.wrap_i64 local.set $n
    local.get $m i32.wrap_i64 local.get $n i32.const 16 i32.mul i32.add local.set $p
    local.get $m i32.wrap_i64 local.get $n i32.const 1 i32.add i32.store offset=4
 end
 local.get $p local.get $k i64.store offset=8
 local.get $p local.get $v i64.store offset=16)
(func $get_or (param $m i64) (param $k i64) (param $fallback i64) (result i64) (local $p i32)
 local.get $m local.get $k call $lookup local.tee $p if local.get $p i64.load offset=16 return end
 local.get $fallback)
(func $map_put (param $m i64) (param $k i64) (param $v i64) (result i64) (local $out i64) (local $n i32)
 local.get $m call $length i32.wrap_i64 local.tee $n i32.const 1 i32.add call $map local.tee $out
 i32.wrap_i64 local.get $m i32.wrap_i64 local.get $n i32.const 16 i32.mul i32.const 8 i32.add memory.copy
 local.get $out local.get $k local.get $v call $insert local.get $out)
(func $map_list (param $m i64) (param $offset i32) (result i64) (local $i i32) (local $out i64)
 i32.const 0 local.get $m call $length i32.wrap_i64 call $new local.set $out
 block loop
  local.get $i local.get $m call $length i32.wrap_i64 i32.ge_u br_if 1
  local.get $out i32.wrap_i64 local.get $i i32.const 8 i32.mul i32.add
  local.get $m i32.wrap_i64 local.get $offset i32.add local.get $i i32.const 16 i32.mul i32.add i64.load offset=8 i64.store offset=8
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $out)
(func $map_text (param $m i64) (result i32) (local $s i64) (local $p i32) (local $i i32)
 i32.const 74 call $string local.set $s
 block loop
   local.get $i local.get $m call $length i32.wrap_i64 i32.ge_u br_if 1
   local.get $i if local.get $s i32.const 68 call $string call $add local.set $s end
   local.get $m i32.wrap_i64 local.get $i i32.const 16 i32.mul i32.add local.set $p
   local.get $s local.get $p i64.load offset=8 call $add i32.const 80 call $string call $add
   local.get $p i64.load offset=16 call $add local.set $s
   local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $s i32.const 62 call $string call $add i32.wrap_i64)
(data (i32.const 74) "\02\00\00\00%[\02\00\00\00: ")

(func $contains_value (param $m i64) (param $v i64) (result i64)
 local.get $m i32.const 8 call $map_list local.get $v call $member call $bool)

(func $same_table (param $a i64) (param $b i64) (param $map i32) (result i32)
 (local $i i64) (local $q i32) (local $p i32)
 local.get $a call $length local.get $b call $length i64.ne if i32.const 0 return end
 block loop
  local.get $i local.get $a call $length i64.ge_u br_if 1
  local.get $map if
    local.get $b local.get $a i32.wrap_i64 local.get $i i32.wrap_i64 i32.const 16 i32.mul i32.add local.tee $p i64.load offset=8
    call $lookup local.tee $q i32.eqz if i32.const 0 return end
    local.get $p i64.load offset=16 local.get $q i64.load offset=16 call $equal i32.eqz if i32.const 0 return end
  else
    local.get $b local.get $a local.get $i call $item call $member i32.eqz if i32.const 0 return end
  end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end i32.const 1)

(func $from_lists (param $keys i64) (param $values i64) (result i64)
 (local $out i64) (local $i i64)
 local.get $keys call $length i32.wrap_i64 call $map local.set $out
 block loop
  local.get $i local.get $keys call $length i64.ge_u br_if 1
  local.get $i local.get $values call $length i64.ge_u br_if 1
  local.get $out local.get $keys local.get $i call $item local.get $values local.get $i call $item call $insert
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out)
(func $from_pairs (param $pairs i64) (result i64) (local $i i64) (local $out i64) (local $pair i64)
 local.get $pairs call $length i32.wrap_i64 call $map local.set $out
 block loop
  local.get $i local.get $pairs call $length i64.ge_u br_if 1
  local.get $pairs local.get $i call $item local.tee $pair call $length i64.const 2 i64.ge_u if
   local.get $out local.get $pair i64.const 0 call $item local.get $pair i64.const 1 call $item call $insert
  end
  local.get $i i64.const 1 i64.add local.set $i br 0
 end end local.get $out)
(func $remove (param i64 i64) (result i64)
 local.get 0 call $tag i32.const 13 i32.eq if
   local.get 0 local.get 1 call $set_remove return end
 local.get 0 local.get 1 call $map_remove)
(func $map_remove (param $m i64) (param $k i64) (result i64)
 (local $out i64) (local $p i32) (local $n i32) (local $i i32)
 local.get $m call $length i32.wrap_i64 local.tee $n call $map local.set $out
 block loop
  local.get $i local.get $n i32.ge_u br_if 1
  local.get $m i32.wrap_i64 local.get $i i32.const 16 i32.mul i32.add local.set $p
  local.get $p i64.load offset=8 local.get $k call $equal i32.eqz if
   local.get $out local.get $p i64.load offset=8 local.get $p i64.load offset=16 call $insert end
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $out)

;; A map iterator yields a tuple for the ordinary pattern matcher.
(func $iterate (param $xs i64) (param $id i32) (result i64)
 (local $i i32) (local $n i32) (local $out i64) (local $pair i64)
 local.get $xs call $tag i32.const 9 i32.eq if local.get $xs call $vector i32.const 0 call $copy return end
 local.get $xs call $tag i32.const 10 i32.ne if local.get $xs call $chars return end
 i32.const 0 local.get $xs call $length i32.wrap_i64 local.tee $n call $new local.set $out
 block loop
  local.get $i local.get $n i32.ge_u br_if 1
  local.get $id i32.const 2 call $new local.tee $pair i32.wrap_i64 i32.const 8 i32.add
  local.get $xs i32.wrap_i64 local.get $i i32.const 16 i32.mul i32.add i32.const 8 i32.add i32.const 16 memory.copy
  local.get $out i32.wrap_i64 local.get $i i32.const 8 i32.mul i32.add local.get $pair i64.store offset=8
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $out)

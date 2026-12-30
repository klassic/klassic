;; Tagged i64 values. Int is sign-extended, Bool, String, Unit and
;; null use high words 1, 2, 3 and 4. Strings point to byte count + UTF-8.
;; Bytes 0..15 are the WASI iovec and the actual byte count.
(data (i32.const 16) "\0a")
(data (i32.const 20) "\04\00\00\00true\05\00\00\00false")
(data (i32.const 40) "\02\00\00\00()\00\00\04\00\00\00null")
(func $grow (param $size i32) (result i32)
 (local $end i32)
 global.get $heap local.get $size i32.add local.tee $end
 global.get $heap i32.lt_u if unreachable end
 local.get $end memory.size i32.const 16 i32.shl i32.gt_u
 if
   local.get $end i32.const 1 i32.sub i32.const 16 i32.shr_u
   i32.const 1 i32.add memory.size i32.sub memory.grow
   i32.const -1 i32.eq if unreachable end
 end
 global.get $heap local.get $end global.set $heap)
(func $tag (param i64) (result i32)
 local.get 0 i64.const 32 i64.shr_u i32.wrap_i64)
(func $bool (param i32) (result i64)
 local.get 0 i64.extend_i32_u i64.const 4294967296 i64.or)
(func $string (param i32) (result i64)
 local.get 0 i64.extend_i32_u i64.const 8589934592 i64.or)
(func $checked (param i64) (result i64)
 local.get 0 local.get 0 i32.wrap_i64 i64.extend_i32_s i64.ne
 if call $overflow end local.get 0)
(func $to_string (param i64) (result i64) local.get 0 call $text call $string)
(func $text (param $v i64) (result i32)
 global.get $busy i32.const 1 i32.add global.set $busy
 local.get $v call $format
 global.get $busy i32.const 1 i32.sub global.set $busy)
(func $format (param $v i64) (result i32)
 (local $p i32) (local $n i64) (local $end i32)
 local.get $v call $tag i32.const 5 i32.eq if local.get $v i32.wrap_i64 call $function_label return end
 local.get $v call $tag i32.const 7 i32.eq if i32.const -1 call $function_label return end
 local.get $v call $tag i32.const 13 i32.eq if local.get $v i32.wrap_i64 i32.const 1 call $sequence_text return end
 local.get $v call $tag i32.const 10 i32.eq if local.get $v call $map_text return end
 local.get $v call $tag i32.const 9 i32.eq if local.get $v call $vector i32.wrap_i64 call $list_text return end
 local.get $v call $tag i32.const 6 i32.eq if local.get $v i32.wrap_i64 call $describe return end
 local.get $v call $tag i32.const 2 i32.eq
 if local.get $v i32.wrap_i64 return end
 local.get $v call $tag i32.const 1 i32.eq
 if i32.const 20 i32.const 28 local.get $v i32.wrap_i64 select return end
 local.get $v call $tag i32.const 3 i32.eq if i32.const 40 return end
 local.get $v call $tag i32.const 4 i32.eq if i32.const 48 return end
 local.get $v call $floating if local.get $v call $real i32.const 0 call $decimal return end
 local.get $v call $word i32.const 1 call $integer)
(func $integer (param $v i64) (param $signed i32) (result i32)
 (local $p i32) (local $n i64) (local $end i32)
 i32.const 32 call $alloc i32.const 32 i32.add local.tee $end local.set $p
 local.get $v local.set $n
 local.get $v i64.const 0 i64.lt_s local.get $signed i32.and
 if i64.const 0 local.get $v i64.sub local.set $n end
 loop $digit
   local.get $p i32.const 1 i32.sub local.tee $p
   local.get $n i64.const 10 i64.rem_u i32.wrap_i64 i32.const 48 i32.add i32.store8
   local.get $n i64.const 10 i64.div_u local.tee $n i64.const 0 i64.ne br_if $digit
 end
 local.get $v i64.const 0 i64.lt_s local.get $signed i32.and
 if local.get $p i32.const 1 i32.sub local.tee $p i32.const 45 i32.store8 end
 local.get $end i32.const 32 i32.sub local.get $end local.get $p i32.sub i32.store
 local.get $end i32.const 28 i32.sub local.get $p local.get $end local.get $p i32.sub memory.copy
 local.get $end i32.const 32 i32.sub)
(func $print (param $v i64) (local $p i32)
 local.get $v call $text local.tee $p i32.const 4 i32.add local.get $p i32.load call $write)
(func $add (param $a i64) (param $b i64) (result i64)
 (local $x i32) (local $y i32) (local $p i32) (local $n i32)
 local.get $a call $tag i32.const 6 i32.eq local.get $b call $tag i32.const 6 i32.eq i32.and
 if local.get $a local.get $b call $concat return end
 local.get $a call $tag i32.const 2 i32.ne
 local.get $b call $tag i32.const 2 i32.ne i32.and
 if
  local.get $a call $floating local.get $b call $floating i32.or if
   local.get $a call $real local.get $b call $real f64.add call $float return end
  local.get $a local.get $b i64.add call $checked return end
 local.get $a call $text local.tee $x i32.load
 local.get $b call $text local.tee $y i32.load
 i32.add local.tee $n i32.const 4 i32.add call $alloc local.tee $p
 local.get $n i32.store
 local.get $p i32.const 4 i32.add local.get $x i32.const 4 i32.add local.get $x i32.load memory.copy
 local.get $p i32.const 4 i32.add local.get $x i32.load i32.add
 local.get $y i32.const 4 i32.add local.get $y i32.load memory.copy
 local.get $p call $string)
(func $scalar_equal (param $a i64) (param $b i64) (result i32)
 local.get $a call $floating local.get $b call $floating i32.and if
  local.get $a call $real local.get $b call $real f64.eq return end
 local.get $a local.get $b call $equal)
(func $equal (param $a i64) (param $b i64) (result i32)
 (local $x i32) (local $y i32) (local $n i32)
 local.get $a call $floating local.get $b call $floating i32.and if
  local.get $a call $real local.get $b call $real f64.eq
  local.get $a call $real local.get $a call $real f64.ne
  local.get $b call $real local.get $b call $real f64.ne i32.and i32.or return end
 local.get $a local.get $b i64.eq if i32.const 1 return end
 local.get $a call $tag local.get $b call $tag i32.ne if i32.const 0 return end
 local.get $a call $tag i32.const 9 i32.eq if
  local.get $a call $vector local.get $b call $vector call $equal return end
 local.get $a call $tag i32.const 11 i32.eq if local.get $a call $word local.get $b call $word i64.eq return end
 local.get $a call $tag i32.const 10 i32.eq if
  local.get $a local.get $b i32.const 1 call $same_table return end
 local.get $a call $tag i32.const 13 i32.eq if
  local.get $a local.get $b i32.const 0 call $same_table return end
 local.get $a call $tag i32.const 6 i32.eq local.get $b call $tag i32.const 6 i32.eq i32.and
 if local.get $a i32.wrap_i64 local.get $b i32.wrap_i64 return_call $same_fields end
 local.get $a call $tag i32.const 2 i32.ne
 local.get $b call $tag i32.const 2 i32.ne i32.or if i32.const 0 return end
 local.get $a i32.wrap_i64 local.tee $x i32.load local.tee $n
 local.get $b i32.wrap_i64 local.tee $y i32.load i32.ne if i32.const 0 return end
 block $done loop $byte
   local.get $n i32.eqz br_if $done
   local.get $x local.get $n i32.add i32.load8_u offset=3
   local.get $y local.get $n i32.add i32.load8_u offset=3
   i32.ne if i32.const 0 return end
   local.get $n i32.const 1 i32.sub local.set $n br $byte
 end end i32.const 1)

(func $new (param $id i32) (param $count i32) (result i64) (local $p i32)
 local.get $count i32.const 8 i32.mul i32.const 8 i32.add call $alloc local.tee $p
 local.get $id i32.store
 local.get $p local.get $count i32.store offset=4
 local.get $p i64.extend_i32_u i64.const 25769803776 i64.or)
;; A nullable aggregate must pass the tag check before dereferencing it.
;; Address zero belongs to host scratch storage, regardless of its contents.
(func $is_layout (param $v i64) (param $id i32) (result i32)
 local.get $v call $tag i32.const 6 i32.ne if i32.const 0 return end
 local.get $v i32.wrap_i64 i32.load local.get $id i32.eq)
(func $length (param i64) (result i64)
 local.get 0 i32.wrap_i64 i32.load offset=4 i64.extend_i32_u)
(func $item (param $v i64) (param $i i64) (result i64)
 local.get $i local.get $v call $length i64.ge_u if unreachable end
 local.get $v i32.wrap_i64 local.get $i i32.wrap_i64 i32.const 8 i32.mul i32.add i64.load offset=8)
(func $tail (param $v i64) (result i64) (local $n i32) (local $out i64)
 local.get $v call $length i32.wrap_i64 local.tee $n i32.eqz if unreachable end
 i32.const 0 local.get $n i32.const 1 i32.sub local.tee $n call $new local.tee $out
 i32.wrap_i64 i32.const 8 i32.add local.get $v i32.wrap_i64 i32.const 16 i32.add
 local.get $n i32.const 8 i32.mul memory.copy local.get $out)
(func $same_fields (param $x i32) (param $y i32) (result i32) (local $n i32)
 local.get $x i64.load local.get $y i64.load i64.ne if i32.const 0 return end
 local.get $x i32.load offset=4 local.set $n
 block loop
   local.get $n i32.eqz br_if 1
   local.get $x i32.const 8 i32.add local.tee $x i64.load
   local.get $y i32.const 8 i32.add local.tee $y i64.load
   local.get $n i32.const 1 i32.sub local.tee $n i32.eqz if (param i64 i64) (result i64 i64)
     return_call $equal end
   call $equal i32.eqz if i32.const 0 return end br 0
 end end i32.const 1)
(func $list_text (param $p i32) (result i32) local.get $p i32.const 0 call $sequence_text)
(data (i32.const 86) "\02\00\00\00%(\01\00\00\00)")
(func $sequence_text (param $p i32) (param $set i32) (result i32) (local $i i32) (local $s i64)
 i32.const 86 i32.const 57 local.get $set select call $string local.set $s
 block loop
   local.get $i local.get $p i32.load offset=4 i32.ge_u br_if 1
   local.get $i if local.get $s i32.const 68 call $string call $add local.set $s end
   local.get $s local.get $p local.get $i i32.const 8 i32.mul i32.add i64.load offset=8 call $add local.set $s
   local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $s i32.const 92 i32.const 62 local.get $set select call $string call $add i32.wrap_i64)
(data (i32.const 57) "\01\00\00\00[\01\00\00\00]")
(data (i32.const 68) "\02\00\00\00, ")

(func $cell (param i64) (result i64) (local $p i32)
 i32.const 8 call $alloc local.tee $p local.get 0 i64.store
 local.get $p i64.extend_i32_u i64.const 34359738368 i64.or)
(func $set_cell (param i64 i64)
 local.get 1 i32.wrap_i64 local.get 0 i64.store)

(func $attempt (param $f i64) (result i64) (local $base i32) (local $depth i32) (local $saved i32)
 global.get $depth local.set $saved global.get $sp local.set $base global.get $busy local.set $depth
 block $caught (result i64)
  try_table (catch $failure $caught)
   local.get $f call $tag i32.const 7 i32.eq if
    local.get $f local.get $f i32.wrap_i64 i32.load call_indirect (param i64) (result i64) drop
   else local.get $f i32.wrap_i64 call_indirect (result i64) drop end
   i32.const 4 call $alloc call $string return
  end unreachable
 end
 local.get $base global.set $sp local.get $depth global.set $busy local.get $saved global.set $depth)

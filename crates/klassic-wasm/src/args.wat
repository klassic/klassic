(func $arguments (result i64)
 (local $n i32) (local $argv i32) (local $i i32) (local $p i32) (local $len i32)
 (local $out i64) (local $s i32)
 i32.const 0 i32.const 4 call $sizes if unreachable end
 i32.const 0 i32.load local.tee $n i32.eqz if i32.const 0 i32.const 0 call $new return end
 local.get $n i32.const 4 i32.mul call $alloc local.tee $argv
 i32.const 4 i32.load call $alloc call $read_args if unreachable end
 ;; argv[0] is the module name.
 i32.const 0 local.get $n i32.const 1 i32.sub call $new local.set $out
 i32.const 1 local.set $i
 block loop
  local.get $i local.get $n i32.ge_u br_if 1
  local.get $argv local.get $i i32.const 4 i32.mul i32.add i32.load local.set $p
  i32.const 0 local.set $len
  block loop
   local.get $p local.get $len i32.add i32.load8_u i32.eqz br_if 1
   local.get $len i32.const 1 i32.add local.set $len br 0
  end end
  local.get $len i32.const 4 i32.add call $alloc local.tee $s local.get $len i32.store
  local.get $s i32.const 4 i32.add local.get $p local.get $len memory.copy
  local.get $out i32.wrap_i64 local.get $i i32.const 8 i32.mul i32.add local.get $s call $string i64.store
  local.get $i i32.const 1 i32.add local.set $i br 0
 end end local.get $out)

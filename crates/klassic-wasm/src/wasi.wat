(import "wasi_snapshot_preview1" "random_get" (func $random_fill (param i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "fd_write" (func $fd_write (param i32 i32 i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "args_sizes_get" (func $sizes (param i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "args_get" (func $read_args (param i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "environ_sizes_get" (func $env_sizes (param i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "environ_get" (func $env_read (param i32 i32) (result i32)))
(import "wasi_snapshot_preview1" "clock_time_get" (func $clock_get (param i32 i64 i32) (result i32)))
(import "wasi_snapshot_preview1" "proc_exit" (func $terminate (param i32)))
(import "wasi_snapshot_preview1" "poll_oneoff" (func $poll_oneoff (param i32 i32 i32 i32) (result i32)))
;; Preview 1 does not expose the system time zone. -1 is std.zone's
;; documented signal to consult configured rules instead.
(func $zone_offset (param i64) (result i64) i64.const -1)
(func $sleep (param $ms i64) (local $p i32)
 (local $start i64) (local $duration i64) (local $remaining i64) (local $elapsed i64)
 local.get $ms i64.const 0 i64.le_s if return end
 i32.const 88 call $alloc local.tee $p i32.const 1 i32.store offset=16
 local.get $p i64.const 1 i64.store offset=32
 local.get $ms i64.const 1000000 i64.mul local.tee $duration local.set $remaining
 call $nanos local.set $start
 ;; A host may round a relative timeout down. Recheck the monotonic
 ;; clock and poll for the balance, with a 1 ms floor to avoid spinning.
 loop $wait
  local.get $p local.get $remaining i64.store offset=24
  local.get $p local.get $p i32.const 48 i32.add i32.const 1 local.get $p i32.const 80 i32.add call $poll_oneoff
  local.get $p i32.load16_u offset=56 i32.or if unreachable end
  call $nanos local.get $start i64.sub local.tee $elapsed local.get $duration i64.ge_u if return end
  local.get $duration local.get $elapsed i64.sub local.tee $remaining i64.const 1000000 i64.lt_u
  if i64.const 1000000 local.set $remaining end
  br $wait
 end)
(func $write (param i32 i32) i32.const 1 local.get 0 local.get 1 call $write_fd)
(func $write_error (param i32 i32) i32.const 2 local.get 0 local.get 1 call $write_fd)
(func $write_fd (param $fd i32) (param $p i32) (param $n i32) (local $done i32)
 block $exit loop $again
   local.get $n i32.eqz br_if $exit
   i32.const 0 local.get $p i32.store
   i32.const 4 local.get $n i32.store
   local.get $fd i32.const 0 i32.const 1 i32.const 8 call $fd_write if unreachable end
   i32.const 8 i32.load local.tee $done i32.eqz if unreachable end
   local.get $p local.get $done i32.add local.set $p
   local.get $n local.get $done i32.sub local.set $n br $again
 end end)

(func $environment (param $key i64) (result i64)
 (local $n i32) (local $env i32) (local $p i32) (local $q i32) (local $i i32)
 i32.const 0 i32.const 4 call $env_sizes if unreachable end
 i32.const 0 i32.load local.tee $n i32.eqz if i64.const 17179869184 return end
 local.get $n i32.const 4 i32.mul call $alloc local.tee $env
 i32.const 4 i32.load call $alloc call $env_read if unreachable end
 block loop
  local.get $n i32.eqz br_if 1
  local.get $env i32.load local.tee $p local.set $q
  block loop
   local.get $q i32.load8_u i32.eqz br_if 1
   local.get $q i32.load8_u i32.const 61 i32.eq br_if 1
   local.get $q i32.const 1 i32.add local.set $q br 0
  end end
  local.get $q i32.load8_u i32.const 61 i32.eq if
   local.get $key local.get $p local.get $q local.get $p i32.sub call $slice_bytes call $equal if
    local.get $q i32.const 1 i32.add local.set $q
    block loop local.get $q local.get $i i32.add i32.load8_u i32.eqz br_if 1
     local.get $i i32.const 1 i32.add local.set $i br 0 end end
    local.get $q local.get $i call $slice_bytes return
   end
  end local.get $env i32.const 4 i32.add local.set $env local.get $n i32.const 1 i32.sub local.set $n br 0
 end end i64.const 17179869184)
(func $nanos (result i64)
 i32.const 1 i64.const 1 i32.const 0 call $clock_get if unreachable end i32.const 0 i64.load)
(func $clock (result i64)
 i32.const 0 i64.const 1000000 i32.const 0 call $clock_get if unreachable end i32.const 0 i64.load i64.const 1000000 i64.div_u)

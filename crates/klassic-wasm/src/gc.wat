;; Precise, non-moving mark/sweep. Payloads are eight-byte aligned.
;; Header words: total bytes, mark/tag, worklist link, free-list link.
;; No collection in a runtime helper. Poll at managed calls and loop edges.
(global $free (mut i32) (i32.const 0))
(global $grey (mut i32) (i32.const 0))
(global $allocated (mut i32) (i32.const 0))
(global $collections (export "collections") (mut i32) (i32.const 0))
(global $busy (mut i32) (i32.const 0))
(global $pinned (mut i64) (i64.const 0))
(func $pointer (param $value i64) (result i32) (local $tag i32)
 local.get $value call $tag local.tee $tag i32.const 2 i32.eq
 local.get $tag i32.const 6 i32.sub i32.const 7 i32.le_u i32.or
 local.get $value i32.wrap_i64 global.get $start i32.gt_u i32.and)
(func $keep (param $value i64) (result i64)
 local.get $value call $pointer if
  global.get $sp global.get $start i32.ge_u if unreachable end
  global.get $sp local.get $value i64.store
  global.get $sp i32.const 8 i32.add global.set $sp
 end local.get $value)
(func $pin (export "pin") (param $value i64) (result i32) (local $node i64)
 i32.const 0 i32.const 2 call $new local.tee $node i32.wrap_i64
 global.get $pinned i64.store offset=8
 local.get $node i32.wrap_i64 local.get $value i64.store offset=16
 local.get $node global.set $pinned local.get $node i32.wrap_i64)
(func (export "unpin") (param $node i32) (local $p i32) (local $next i64)
 global.get $pinned i32.wrap_i64 local.tee $p local.get $node i32.eq
 if local.get $p i64.load offset=8 global.set $pinned return end
 block loop
  local.get $p i32.eqz br_if 1
  local.get $p i64.load offset=8 local.tee $next i32.wrap_i64 local.get $node i32.eq
  if local.get $p local.get $node i64.load offset=8 i64.store offset=8 return end
  local.get $next i32.wrap_i64 local.set $p br 0
 end end)
(func $mark (param $v i64) (local $p i32)
 local.get $v call $pointer i32.eqz if return end
 local.get $v i32.wrap_i64 i32.const 16 i32.sub local.tee $p
 i32.load offset=4 if return end
 local.get $p local.get $v call $tag i32.store offset=4
 local.get $p global.get $grey i32.store offset=8 local.get $p global.set $grey)
(func $trace (param $p i32) (local $tag i32) (local $n i32)
 local.get $p i32.load offset=4 local.set $tag
 local.get $tag i32.const 2 i32.eq local.get $tag i32.const 11 i32.sub i32.const 1 i32.le_u i32.or if return end
 local.get $tag i32.const 8 i32.eq local.get $tag i32.const 9 i32.eq i32.or
 if local.get $p i64.load offset=16 call $mark return end
 local.get $p i32.load offset=20 local.set $n
 local.get $tag i32.const 10 i32.eq if local.get $n i32.const 2 i32.mul local.set $n end
 block loop
   local.get $n i32.eqz br_if 1
   local.get $p local.get $n i32.const 8 i32.mul i32.add i64.load offset=16 call $mark
   local.get $n i32.const 1 i32.sub local.set $n br 0
 end end)
(func $collect (local $p i32) (local $size i32) (local $last i32)
 global.get $collections i32.const 1 i32.add global.set $collections
 global.get $pinned call $mark call $mark_globals
 global.get $roots local.set $p
 block loop
   local.get $p global.get $sp i32.ge_u br_if 1
   local.get $p i64.load call $mark
   local.get $p i32.const 8 i32.add local.set $p br 0
 end end
 block loop
   global.get $grey local.tee $p i32.eqz br_if 1
   local.get $p i32.load offset=8 global.set $grey
   local.get $p call $trace br 0
 end end
 i32.const 0 global.set $free
 global.get $start local.set $p
 block loop
   local.get $p global.get $heap i32.ge_u br_if 1
   local.get $p i32.load local.tee $size i32.eqz if unreachable end
   local.get $p i32.load offset=4 if
     local.get $p i32.const 0 i32.store offset=4
     i32.const 0 local.set $last
   else
     local.get $last if
       local.get $last local.get $last i32.load local.get $size i32.add i32.store
     else
       local.get $p global.get $free i32.store offset=12
       local.get $p global.set $free local.get $p local.set $last
     end
   end
   local.get $p local.get $size i32.add local.set $p br 0
 end end
 i32.const 0 global.set $allocated)
;; Let the collection interval grow with large heaps. Small, short-lived
;; allocations still trigger the first collection after 256 KiB.
(func $poll
 global.get $allocated global.get $heap global.get $start i32.sub i32.const 1 i32.shr_u
 i32.const 262144 i32.add i32.ge_u global.get $busy i32.eqz i32.and
 if call $collect end)
(func $alloc (param $size i32) (result i32)
 (local $p i32) (local $prev i32) (local $next i32) (local $rest i32)
 local.get $size i32.const 2147418112 i32.gt_u if unreachable end
 local.get $size i32.const 23 i32.add i32.const -8 i32.and local.set $size
 global.get $allocated local.get $size i32.add global.set $allocated
 global.get $free local.set $p
 block $found loop $scan
   local.get $p i32.eqz if
     local.get $size call $grow local.set $p br $found
   end
   local.get $p i32.load offset=12 local.set $next
   local.get $p i32.load local.get $size i32.ge_u if
     local.get $p i32.load local.get $size i32.sub local.tee $rest i32.const 24 i32.ge_u
     if
       local.get $p local.get $size i32.add local.tee $rest local.get $next i32.store offset=12
       local.get $rest local.get $p i32.load local.get $size i32.sub i32.store
       local.get $rest i32.const 0 i32.store offset=4
       local.get $rest local.set $next
     else local.get $p i32.load local.set $size end
     local.get $prev if local.get $prev local.get $next i32.store offset=12
       else local.get $next global.set $free end
     local.get $p i32.const 0 local.get $size memory.fill br $found
   end
   local.get $p local.set $prev local.get $next local.set $p br $scan
 end end
 local.get $p local.get $size i32.store
 local.get $p i32.const 16 i32.add)

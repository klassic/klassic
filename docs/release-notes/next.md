Faster builds:

- A program of 30,000 lines builds in a bit more than half the time, and `klassic check`
  of it takes half. After copying generic functions for the types they are used at, the
  compiler checks only what changed.
- A program that imports `std.http` builds in a quarter less time.

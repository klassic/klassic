## New

- **Library:** `std.sqlite`, databases in a file, by the SQLite of the system.

## Fixed

- On Windows, a program read its arguments, paths and environment variables in
  the code page of the system, where other characters turned into `?`. They are
  UTF-8 now, from Windows 10 version 1903 on.

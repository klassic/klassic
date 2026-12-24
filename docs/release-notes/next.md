## Added

- The installers put Klassic on your `PATH`: `install.sh` in the file of your
  shell, `install.ps1` in the `PATH` of the user. `KLASSIC_NO_MODIFY_PATH=1`
  leaves both alone.
- `klassic upgrade` replaces the compiler by the latest release, or by the one
  that is named.
- `klassic vscode` installs the extension of the release into Visual Studio
  Code, VSCodium, Cursor, Windsurf and Antigravity.
- The extension offers to install Klassic when it finds none, and also looks
  where the installer puts it.

## Changed

- Numbers, booleans and characters in lists, maps, sets, tuples, records and
  enums no longer take an object each: a list of 6 million `Int`s is built in
  0.8 seconds instead of 2, and a map of 1.2 million items in 1.5 instead of
  3.6, with less memory. Making a map or a set from a list takes about half the
  time besides.
- Programs that build large data take up to a third less time and half the
  processor time, because helping the collector no longer wakes its threads each
  time.
- `push` and `pop` of arrays take a third of the time, and with them `gunzip`
  less than half.
- Programs that work with records, trees and strings take 15 to 30% less time:
  a reference is made known to the collector only if the collector may run
  before it is used again.

## Fixed

- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it. The default heap is as large there as on
  the other systems, so a program can keep about 1.9 GB of data alive instead of
  380 MB.

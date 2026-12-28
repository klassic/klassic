More for `std.gui`:

- Tables show only the rows with certain words (`filterRows`, `filterRowsBy`), put
  them in groups that open and close (`groupRows`), and have a line with totals
  below (`setTotals`). `shownRows` lists the rows that are shown.
- Pictures can be part of the program: `embeddedPicture(FileInput#embedded("logo.png"))`
  goes wherever the path of a picture does. `setIcon(window, picture)` gives a window
  an icon.

Also new:

- `klassic build --icon` takes ICO files too, and on Linux the windows of the program
  have the icon.
- `favicon` of a router of `std.web` gives the pages an icon.

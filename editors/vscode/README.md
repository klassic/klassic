# Klassic for Visual Studio Code

For `.kl` files: highlighting, errors while you type, the type of what is under
the pointer, completion, going to declarations, an outline, and Format
Document. The buttons at the top right run, debug and profile the file. F5
debugs it too, with breakpoints and the values of variables, if `gdb` 14 or
later or `lldb-dap` is installed. The `@test` functions of open files are in the
view of tests.

Everything but the highlighting comes from the compiler, so
[Klassic](https://github.com/klassic/klassic) has to be installed. If it is not,
the extension offers to do it. If `klassic` is neither in your `PATH` nor where
its installer puts it, set `klassic.path`.

[The Klassic Book](https://klassic.github.io/klassic/) teaches the language.

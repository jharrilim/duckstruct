# SQLite 3.55.0

`sqlite3.c` and `sqlite3.h`, unchanged, from `sqlite-amalgamation-3550000.zip`:

- Source: https://sqlite.org/2026/sqlite-amalgamation-3550000.zip
- SHA3-256 of the zip: `d1ae05ff834bde94ce8d795034d3727ea12fae09711b96703539ba580b824214`
- License: public domain (https://sqlite.org/copyright.html)

`ds` carries them, and compiles them into programs that use the `sqlite` module
(`crates/compile/src/link.rs`). To update, replace both files with a newer release's,
after checking its SHA3-256 against https://sqlite.org/download.html, and this page.

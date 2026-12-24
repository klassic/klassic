# Databases

`std.postgres` speaks the protocol of PostgreSQL itself. Nothing has to be
installed beside the program, on any system.

```kl,norun
import std.postgres

val db = connectPostgres("postgres://shop:secret@localhost:5432/shop")
db.execute("insert into customers(name, city) values ($1, $2)", ["Aoi", "Kyoto"])
foreach(row in db.query("select id, name from customers where city = $1", ["Kyoto"])) {
  println("#{row.long("id")} #{row.text("name")}")
}
db.close()
```

Values never belong into the text of a statement. `$1`, `$2` and so on stand for
them there, and they travel apart from it, so no value can change what the
statement does. They are given as text, which the server reads as the type it
needs; `null` is allowed where the list has the type `List<String?>`.

| | |
|---|---|
| `db.query(sql, values)` | The rows, as a list. |
| `db.each(sql, values, f)` | Give each row to `f` without keeping them, for large results. |
| `db.execute(sql, values)` | How many rows the statement changed, a `Long`. |
| `db.transaction(() => ...)` | The value of the function, whose statements count all together or, if it fails, not at all. |
| `db.errorCode()` | The SQLSTATE of the last statement, or `""` if it did not fail. |
| `db.close()`, `db.isClosed()` | |

A row answers `text`, `int`, `long`, `double`, `decimal`, `boolean`, `time`
(milliseconds since the epoch) and `bytes` for the name of a column. These fail
for `null`; `isNull(name)` asks for it, and `get(name)` is the text or `null`.
`numeric` columns go with `decimal`, whose numbers
[`std.decimal`](stdlib-modules.md#stddecimal) calculates with exactly. A value
for a `bytea` is made by `pgBytes(bytes)`.

## Errors

A statement that fails stops the program unless `attempt` receives the error. The
SQLSTATE tells one kind from another:

```kl,norun
import std.postgres
import std.result

val db = connectPostgres("postgres://shop:secret@localhost/shop")
attempt(() => db.execute("insert into customers(id) values (1)")) match {
  case Ok(_) => println("added")
  case Err(message) => println(if(db.errorCode() == "23505") "there already" else message)
}
```

`transaction` rolls back before it passes an error on. If a statement in it has
failed and the function goes on regardless, the server cannot commit any more,
and `transaction` fails as well.

## Several threads

One connection does one thing at a time; a second thread that uses it meanwhile
gets an error, and so does a statement inside `each`. A server keeps a pool:

```kl,norun
import std.postgres

val pool = postgresPool("postgres://shop:secret@localhost/shop", 10)
val count = pool.use((db) => db.query("select count(*) as n from customers")[0].long("n"))
```

`use` waits while all connections are taken. It opens them when they are needed
and replaces those that broke. A transaction that was left open is not passed on.

## The address

`postgres://user:password@host:port/database`, with `%40` for an `@` in the
password and so on. The port is 5432 and the database that of the user's name if
they are left out. Behind a `?` can stand:

- `sslmode`: `verify-full`, `verify-ca` and `require` all encrypt the connection
  and check the certificate of the server, including its name. `disable` does
  neither. Without it, connections to this machine are not encrypted and all
  others are.
- `sslrootcert`: a PEM file with the authorities to trust instead of the system's.
- `connect_timeout`: seconds, 30 if not given.
- Any setting of the server, such as `application_name` or `statement_timeout`.

A server can ask for the password by SCRAM-SHA-256, MD5 or in plain text.
Certificates of clients, `COPY` and `LISTEN` are not supported. A password with
characters that are not ASCII is sent as it is, without the normal form that
SCRAM asks for.

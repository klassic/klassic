# Databases

There are four modules: `std.postgres` for a PostgreSQL server,
[`std.mysql`](#mysql-and-mariadb) for one of MySQL or MariaDB,
[`std.sqlite`](#sqlite) for a database in a file, and [`std.redis`](#redis) for a
Redis or Valkey server.

## PostgreSQL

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

### Rows as records

`decodeRows` makes values of a record of them, whose parts are found by the names of
the columns; `first_name` fills `firstName` as well. `T?` takes null.

```kl,norun
import std.postgres

record Customer { id: Long; firstName: String; age: Int? }

val db = connectPostgres("postgres://shop:secret@localhost/shop")
val customers: List<#Customer> = decodeRows(db.query("select id, first_name, age from customers"))
```

A row that does not fit is an error: `row 3: age needs a whole number, not "x"`.
The parts can be what [`std.json`](stdlib-modules.md#stdjson) can read, `Date` and
`Decimal` included, and a text with JSON in it fills a list, a map or a record.

### Errors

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

### Several threads

One connection does one thing at a time; a second thread that uses it meanwhile
gets an error, and so does a statement inside `each`. A server keeps a pool:

```kl,norun
import std.postgres

val pool = postgresPool("postgres://shop:secret@localhost/shop", 10)
val count = pool.use((db) => db.query("select count(*) as n from customers")[0].long("n"))
```

`use` waits while all connections are taken. It opens them when they are needed
and replaces those that broke. A transaction that was left open is not passed on.

### The address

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

## MySQL and MariaDB

`std.mysql` speaks the protocol of these servers itself, and nothing has to be installed
beside the program. It is used like `std.postgres`:

```kl,norun
import std.mysql

val db = connectMysql("mysql://shop:secret@localhost:3306/shop")
db.execute("insert into customers(name, city) values (?, ?)", ["Aoi", "Kyoto"])
println(db.lastId())
foreach(row in db.query("select id, name from customers where city = ?", ["Kyoto"])) {
  println("#{row.long("id")} #{row.text("name")}")
}
db.close()
```

`query`, `each`, `execute`, `transaction`, `close`, `isClosed`, the rows, `decodeRows`,
and `mysqlPool(url, size)` with `use` are as described above. What differs:

- Each value has a `?` in the statement. A statement with values is kept ready by the
  server and quicker the next time, so leave its text the same.
- `db.errorCode()` is the number of the error, such as 1062 for a value that was there
  already, or 0. `db.lastId()` is the last `auto_increment`.
- `execute` counts the rows that changed; one that had the new values already does not.
- Times are in UTC: `now()` gives it, and `row.time(name)` takes a `datetime` for it.
- `mysqlBytes(bytes)` makes a value for a `blob`. `row.boolean(name)` reads a `tinyint`
  or a `bit`.
- `create table` and other statements that change tables end a transaction in MySQL.
  `transaction` then fails, as it does when the server has ended one after a deadlock,
  even if the function went on.

In the address, `ssl-mode` is `verify_identity` or `disabled`; without it, connections to
this machine are not encrypted and all others are. `ssl-ca` is a PEM file with the
authorities to trust instead of the system's, and `connect-timeout` a number of seconds.
A server can ask for the password by `caching_sha2_password`, `sha256_password` or
`mysql_native_password`, which are the usual ways, and over an encrypted connection in
plain text. `load data local` and `client_ed25519` are not supported.

## SQLite

`std.sqlite` keeps a database in a file, for a program that has its data to
itself. It uses the SQLite that comes with Windows and macOS. On Linux it needs
`libsqlite3.so.0`, the package `libsqlite3-0` or `sqlite`, which most systems
have.

```kl,norun
import std.sqlite

val db = openSqlite("shop.db")
db.script("create table if not exists customers(id integer primary key, name text not null, age integer)")
db.execute("insert into customers(name, age) values (?, ?)", [SqlText("Aoi"), SqlInt(31)])
foreach(row in db.query("select id, name from customers where age > ?", [SqlInt(30)])) {
  println("#{row.long("id")} #{row.text("name")}")
}
db.close()
```

`openSqlite` makes the file if there is none; with `readOnly = true` it has to be
there. `":memory:"` is a database that lasts until it is closed.

SQLite has types for values rather than for columns, and a text never equals a
number, so each value says what it is: `SqlText(s)`, `SqlInt(n)`, `SqlDouble(x)`,
`SqlBytes(bytes)` or `SqlNull`. The first `?` stands for the first of them, and so
on.

| | |
|---|---|
| `db.query(sql, values)` | The rows, as a list. |
| `db.each(sql, values, f)` | Give each row to `f` without keeping them, for large results. |
| `db.execute(sql, values)` | How many rows the statement changed. |
| `db.script(sql)` | Run any number of statements without values. |
| `db.transaction(() => ...)` | The value of the function, whose statements count all together or, if it fails, not at all. |
| `db.lastId()` | The `integer primary key` of the row inserted last. |
| `db.errorCode()` | The extended result code of the last statement, such as 2067 for a value that had to be unique, or 0 if it did not fail. |
| `db.timeout(millis)` | For how long a statement waits while another program writes; 5 seconds at first. |
| `db.close()`, `db.isClosed()` | |

A row answers `text`, `int`, `long`, `double`, `boolean` (1 and 0) and `bytes` for
the name of a column. These fail for null and for a value of another kind;
`isNull(name)` asks for null, and `get(name)` answers the `SqliteValue`, whatever it
is.

`val customers: List<#Customer> = decodeRows(db.query("select * from customers"))`
makes records of the rows, as [above](#rows-as-records).

Each statement outside a transaction waits until it is safely on the disk, so
many changes in one `transaction` take a fraction of the time. References between
tables are checked, which SQLite by itself leaves out.

As with every [library of the system](../native/foreign-functions.md#threads),
only the main thread can use it, and a program for Linux is dynamically linked.

## Redis

`std.redis` speaks the protocol of Redis itself, for values that many programs share,
queues, rankings and messages:

```kl,norun
import std.redis

val redis = connectRedis("redis://localhost")
redis.set("greeting", "hello", seconds = 60L)
println(redis.get("greeting"))               // hello
println(redis.increment("visits"))           // 1
redis.append("jobs", "resize image 7")       // for another program that calls
println(redis.awaitFirst("jobs"))            // redis.awaitFirst("jobs")
```

An address is `redis://user:password@host:port/0`; `rediss://` encrypts the connection
and checks the certificate of the server. Several threads can use one connection. When
the server or the network has cut it, the next command makes a new one; a command that
was under way is a run-time error, since it may have been done or not.

| | |
|---|---|
| `get(key)`, `getAll(keys)`, `has(key)` | A value or `null`. |
| `set(key, value, seconds = 0L, onlyIfNew = false)` | Keep a value, if asked only for some time or only if there is none. |
| `remove(key)`, `expire(key, seconds)`, `secondsLeft(key)`, `keys(pattern)` | |
| `increment(key, by = 1L)` | Count, without losing the counts of others. |
| `setField(key, field, value)`, `getField`, `removeField`, `fields(key)` | Several values under one key. |
| `append(key, value)`, `takeFirst(key)`, `awaitFirst(key, seconds)`, `items(key)`, `itemCount(key)` | A list or a queue. |
| `addMember(key, member)`, `removeMember`, `hasMember`, `members(key)` | A set. |
| `setScore(key, member, score)`, `addScore`, `score`, `ranking(key, from, to, highest)` | Members in the order of a number. |
| `publish(channel, message)`, `subscribe(channels, (channel, text) => ...)` | Messages for all who listen at that time. `subscribe` goes on until the function answers false and needs a connection of its own. |
| `command(["OBJECT", "ENCODING", key])` | Any other command; it answers a `RedisValue`. |
| `pipeline(commands)`, `transaction(commands)` | Several commands at once, the second without those of others in between. |

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <sqlite3.h>
#include <stdint.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <sys/stat.h>
#endif
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* A session owns one connection. The finalizer also covers sessions
   abandoned without an explicit close. OCaml serializes access and close. */
#define Db_val(v) (*((sqlite3 **)Data_custom_val(v)))

static void release_handle(value handle)
{
  if (Db_val(handle) != NULL) {
    sqlite3_close_v2(Db_val(handle));
    Db_val(handle) = NULL;
  }
}

static struct custom_operations handle_ops = {
  .identifier = "datascript.sqlite.session",
  .finalize = release_handle
};

static sqlite3 *connection(value handle)
{
  sqlite3 *db = Db_val(handle);
  if (!db) caml_invalid_argument("SQLite session is closed");
  return db;
}

static void fail_sqlite(sqlite3 *db, const char *context)
{
  const char *message = db == NULL ? "unknown SQLite error" : sqlite3_errmsg(db);
  char buffer[1024];
  snprintf(buffer, sizeof(buffer), "SQLite error while running %s: %s", context, message);
  caml_failwith(buffer);
}

static void check_sqlite(sqlite3 *db, int rc, const char *context)
{
  if (rc != SQLITE_OK && rc != SQLITE_DONE && rc != SQLITE_ROW) {
    fail_sqlite(db, context);
  }
}

static void exec_sql(sqlite3 *db, const char *sql)
{
  check_sqlite(db, sqlite3_exec(db, sql, NULL, NULL, NULL), sql);
}

static void ensure_schema(sqlite3 *db)
{
  exec_sql(
    db,
    "create table if not exists kvs "
    "(address text primary key not null, payload text not null);");
}

static value make_some(value payload)
{
  CAMLparam1(payload);
  CAMLlocal1(result);
  result = caml_alloc(1, 0);
  Store_field(result, 0, payload);
  CAMLreturn(result);
}

CAMLprim value datascript_sqlite_open(value raw_path)
{
  CAMLparam1(raw_path);
  CAMLlocal1(handle);
  if (!caml_string_is_c_safe(raw_path)) caml_invalid_argument("invalid SQLite path");
  handle = caml_alloc_custom_mem(&handle_ops, sizeof(sqlite3 *), 65536);
  sqlite3 *db = NULL;
  int rc = sqlite3_open(String_val(raw_path), &db);
  Db_val(handle) = db;
  if (rc != SQLITE_OK) fail_sqlite(db, "open database");
  CAMLreturn(handle);
}

CAMLprim value datascript_sqlite_initialize(value handle)
{
  CAMLparam1(handle);
  ensure_schema(connection(handle));
  CAMLreturn(Val_unit);
}

/* Capture identity at open. A symlink or a hard link can name the same
   file, and a pathname can later be reused for a different database. */
CAMLprim value datascript_sqlite_file_id(value handle, value raw_path)
{
  CAMLparam2(handle, raw_path);
  sqlite3 *db = connection(handle);
  const char *path = sqlite3_db_filename(db, "main");
  if (!path || !*path) CAMLreturn(Val_none); /* anonymous or temporary */
  char key[80];
#ifdef _WIN32
  HANDLE file = INVALID_HANDLE_VALUE;
  BY_HANDLE_FILE_INFORMATION info;
  if (sqlite3_file_control(db, "main", SQLITE_FCNTL_WIN32_GET_HANDLE, &file) != SQLITE_OK ||
      !GetFileInformationByHandle(file, &info))
    caml_failwith("SQLite file identity unavailable at open");
  snprintf(key, sizeof(key), "sqlite:%lu:%lu:%lu",
           info.dwVolumeSerialNumber, info.nFileIndexHigh, info.nFileIndexLow);
#else
  struct stat st;
  if (stat(path, &st) != 0) caml_failwith("SQLite file identity unavailable at open");
  int moved = 0;
  int rc = sqlite3_file_control(db, "main", SQLITE_FCNTL_HAS_MOVED, &moved);
  if (rc == SQLITE_NOTFOUND) {
    /* The VFS cannot verify the open file. Before any schema operation,
       reopen the existing file between two identity checks. This also
       covers a file just created by the initial open. */
    release_handle(handle);
    db = NULL;
    rc = sqlite3_open_v2(String_val(raw_path), &db, SQLITE_OPEN_READWRITE, NULL);
    Db_val(handle) = db;
    if (rc != SQLITE_OK) fail_sqlite(db, "reopen database");
    path = sqlite3_db_filename(db, "main");
    struct stat after;
    if (!path || stat(path, &after) != 0 ||
        after.st_dev != st.st_dev || after.st_ino != st.st_ino)
      caml_failwith("SQLite file moved during open");
  } else if (rc != SQLITE_OK || moved) {
    caml_failwith("SQLite file identity unavailable at open");
  }
  snprintf(key, sizeof(key), "sqlite:%ju:%ju", (uintmax_t)st.st_dev, (uintmax_t)st.st_ino);
#endif
  CAMLreturn(make_some(caml_copy_string(key)));
}

CAMLprim value datascript_sqlite_close(value handle)
{
  CAMLparam1(handle);
  release_handle(handle);
  CAMLreturn(Val_unit);
}

static _Noreturn void fail_batch(sqlite3 *db, sqlite3_stmt *stmt, const char *operation)
{
  /* Preserve the original error before cleanup changes the connection state. */
  char message[1024];
  snprintf(message, sizeof(message), "SQLite error %s kvs batch: %s", operation, sqlite3_errmsg(db));
  sqlite3_finalize(stmt);
  if (!sqlite3_get_autocommit(db)) exec_sql(db, "rollback;");
  caml_failwith(message);
}

/* A single SELECT keeps root and tail on the same SQLite snapshot. */
static int read_head(sqlite3 *db, sqlite3_stmt **stmt)
{
  const char *sql =
    "select (select payload from kvs where address = '0'),"
    "       (select payload from kvs where address = '1');";
  return sqlite3_prepare_v2(db, sql, -1, stmt, NULL) == SQLITE_OK &&
         sqlite3_step(*stmt) == SQLITE_ROW;
}

CAMLprim value datascript_sqlite_head(value handle)
{
  CAMLparam1(handle);
  CAMLlocal2(head, payload);
  sqlite3 *db = connection(handle);
  sqlite3_stmt *stmt = NULL;
  if (!read_head(db, &stmt)) {
    sqlite3_finalize(stmt);
    fail_sqlite(db, "read storage head");
  }
  head = caml_alloc_tuple(2);
  for (int i = 0; i < 2; ++i) {
    payload = Val_none;
    if (sqlite3_column_type(stmt, i) != SQLITE_NULL) {
      const unsigned char *text = sqlite3_column_text(stmt, i);
      payload = caml_alloc_initialized_string(sqlite3_column_bytes(stmt, i), (const char *)text);
      payload = make_some(payload);
    }
    Store_field(head, i, payload);
  }
  sqlite3_finalize(stmt);
  CAMLreturn(head);
}

static bool column_matches(sqlite3_stmt *stmt, int column, value expected)
{
  if (sqlite3_column_type(stmt, column) == SQLITE_NULL) return expected == Val_none;
  if (expected == Val_none) return false;
  value payload = Field(expected, 0);
  const unsigned char *text = sqlite3_column_text(stmt, column);
  size_t size = sqlite3_column_bytes(stmt, column);
  return text && size == caml_string_length(payload) && !memcmp(text, String_val(payload), size);
}

CAMLprim value datascript_sqlite_store(value handle, value raw_entries, value expected)
{
  CAMLparam3(handle, raw_entries, expected);
  sqlite3 *db = connection(handle);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "replace into kvs (address, payload) values (?, ?);";

  ensure_schema(db);
  exec_sql(db, "begin immediate transaction;");
  if (expected != Val_none) {
    if (!read_head(db, &stmt)) goto failed;
    value head = Field(expected, 0);
    bool matches = column_matches(stmt, 0, Field(head, 0)) &&
                   column_matches(stmt, 1, Field(head, 1));
    sqlite3_finalize(stmt);
    stmt = NULL;
    if (!matches) {
      exec_sql(db, "rollback;");
      caml_invalid_argument("stale storage snapshot");
    }
  }
  if (sqlite3_prepare_v2(db, sql, -1, &stmt, NULL) != SQLITE_OK) goto failed;
  for (value cursor = raw_entries; cursor != Val_emptylist; cursor = Field(cursor, 1)) {
    value pair = Field(cursor, 0);
    value address = Field(pair, 0);
    value payload = Field(pair, 1);
    if (sqlite3_bind_text(stmt, 1, String_val(address), -1, SQLITE_TRANSIENT) != SQLITE_OK ||
        sqlite3_bind_text(stmt, 2, String_val(payload), caml_string_length(payload), SQLITE_TRANSIENT)
          != SQLITE_OK ||
        sqlite3_step(stmt) != SQLITE_DONE ||
        sqlite3_reset(stmt) != SQLITE_OK) goto failed;
  }

  sqlite3_finalize(stmt);
  stmt = NULL;
  if (sqlite3_exec(db, "commit;", NULL, NULL, NULL) != SQLITE_OK) goto failed;
  CAMLreturn(Val_unit);

failed:
  fail_batch(db, stmt, "storing");
}

CAMLprim value datascript_sqlite_restore(value handle, value raw_address)
{
  CAMLparam2(handle, raw_address);
  CAMLlocal2(payload, result);
  sqlite3 *db = connection(handle);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "select payload from kvs where address = ?;";

  ensure_schema(db);
  check_sqlite(db, sqlite3_prepare_v2(db, sql, -1, &stmt, NULL), sql);
  check_sqlite(db, sqlite3_bind_text(stmt, 1, String_val(raw_address), -1, SQLITE_TRANSIENT), sql);

  int rc = sqlite3_step(stmt);
  if (rc == SQLITE_ROW) {
    const unsigned char *text = sqlite3_column_text(stmt, 0);
    int bytes = sqlite3_column_bytes(stmt, 0);
    payload = caml_alloc_string(bytes);
    memcpy(Bytes_val(payload), text, bytes);
    result = make_some(payload);
  } else if (rc == SQLITE_DONE) {
    result = Val_none;
  } else {
    sqlite3_finalize(stmt);
    fail_sqlite(db, sql);
  }

  sqlite3_finalize(stmt);
  CAMLreturn(result);
}

CAMLprim value datascript_sqlite_list_addresses(value handle)
{
  CAMLparam1(handle);
  CAMLlocal3(result, cell, address);
  sqlite3 *db = connection(handle);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "select address from kvs order by address desc;";

  ensure_schema(db);
  check_sqlite(db, sqlite3_prepare_v2(db, sql, -1, &stmt, NULL), sql);
  result = Val_emptylist;
  while (true) {
    int rc = sqlite3_step(stmt);
    if (rc == SQLITE_DONE) {
      break;
    }
    if (rc != SQLITE_ROW) {
      sqlite3_finalize(stmt);
      fail_sqlite(db, sql);
    }
    address = caml_copy_string((const char *)sqlite3_column_text(stmt, 0));
    cell = caml_alloc(2, 0);
    Store_field(cell, 0, address);
    Store_field(cell, 1, result);
    result = cell;
  }

  sqlite3_finalize(stmt);
  CAMLreturn(result);
}

CAMLprim value datascript_sqlite_delete(value handle, value raw_addresses)
{
  CAMLparam2(handle, raw_addresses);
  if (raw_addresses == Val_emptylist) CAMLreturn(Val_unit);

  sqlite3 *db = connection(handle);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "delete from kvs where address = ?;";

  ensure_schema(db);
  exec_sql(db, "begin immediate transaction;");
  if (sqlite3_prepare_v2(db, sql, -1, &stmt, NULL) != SQLITE_OK) goto failed;
  for (value cursor = raw_addresses; cursor != Val_emptylist; cursor = Field(cursor, 1)) {
    value address = Field(cursor, 0);
    if (sqlite3_bind_text(stmt, 1, String_val(address), -1, SQLITE_TRANSIENT) != SQLITE_OK ||
        sqlite3_step(stmt) != SQLITE_DONE ||
        sqlite3_reset(stmt) != SQLITE_OK) goto failed;
  }

  sqlite3_finalize(stmt);
  stmt = NULL;
  if (sqlite3_exec(db, "commit;", NULL, NULL, NULL) != SQLITE_OK) goto failed;
  CAMLreturn(Val_unit);

failed:
  fail_batch(db, stmt, "deleting");
}

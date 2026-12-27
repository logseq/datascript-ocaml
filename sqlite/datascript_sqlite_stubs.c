#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <sqlite3.h>
#include <zstd.h>
#include <pthread.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct cached_db {
  char *path;
  sqlite3 *db;
  struct cached_db *next;
} cached_db;

static cached_db *db_cache = NULL;
static pthread_mutex_t db_cache_mutex = PTHREAD_MUTEX_INITIALIZER;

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

enum { COMPRESSION_LEVEL = 3, MAX_RAW_SIZE = 16 * 1024 * 1024 };

static void free_compressor(void *compressor)
{
  ZSTD_freeCCtx(compressor);
}

static size_t compression_capacity(size_t size)
{
  return size >= 128 && size <= MAX_RAW_SIZE ? size - 1 : 0;
}

static size_t compress_payload(ZSTD_CCtx *ctx, const void *text, size_t size, void *buf)
{
  size_t capacity = compression_capacity(size);
  if (!ctx || !capacity) return 0;
  size_t len = ZSTD_compressCCtx(ctx, buf, capacity, text, size, COMPRESSION_LEVEL);
  return ZSTD_isError(len) ? 0 : len;
}

static void pack_payload(sqlite3_context *ctx, int argc, sqlite3_value **argv)
{
  (void)argc;
  const unsigned char *text = sqlite3_value_text(argv[0]);
  int size = sqlite3_value_bytes(argv[0]);
  if (!text) {
    sqlite3_result_error_nomem(ctx);
    return;
  }
  void *buf = sqlite3_malloc(compression_capacity(size));
  size_t len = buf ? compress_payload(sqlite3_user_data(ctx), text, size, buf) : 0;
  if (len) sqlite3_result_blob(ctx, buf, len, sqlite3_free);
  else {
    sqlite3_free(buf);
    sqlite3_result_value(ctx, argv[0]);
  }
}

static size_t frame_size(const void *buf, size_t size)
{
  if (!buf) return 0;
  unsigned long long len = ZSTD_getFrameContentSize(buf, size);
  return len <= MAX_RAW_SIZE ? len : 0;
}

CAMLprim value datascript_sqlite_decompress_content(value frame)
{
  CAMLparam1(frame);
  CAMLlocal1(result);
  size_t size = caml_string_length(frame);
  size_t len = frame_size(String_val(frame), size);
  if (!len) caml_failwith("Invalid compressed SQLite payload");
  result = caml_alloc_string(len);
  if (ZSTD_decompress(Bytes_val(result), len, String_val(frame), size) != len)
    caml_failwith("Invalid compressed SQLite payload");
  CAMLreturn(result);
}

static value read_payload(sqlite3_stmt *stmt)
{
  if (sqlite3_column_type(stmt, 0) != SQLITE_BLOB) {
    const unsigned char *text = sqlite3_column_text(stmt, 0);
    if (!text) {
      sqlite3_finalize(stmt);
      caml_raise_out_of_memory();
    }
    return caml_alloc_initialized_string(sqlite3_column_bytes(stmt, 0), (const char *)text);
  }

  const unsigned char *buf = sqlite3_column_blob(stmt, 0);
  int size = sqlite3_column_bytes(stmt, 0);
  size_t len = frame_size(buf, size);
  if (!len) goto invalid;
  value payload = caml_alloc_string(len);
  size_t written = ZSTD_decompress(Bytes_val(payload), len, buf, size);
  if (written == len) return payload;

invalid:
  sqlite3_finalize(stmt);
  caml_failwith("Invalid compressed SQLite payload");
}

static sqlite3 *open_db(value raw_path)
{
  const char *path = String_val(raw_path);
  sqlite3 *db = NULL;

  pthread_mutex_lock(&db_cache_mutex);
  for (cached_db *entry = db_cache; entry != NULL; entry = entry->next) {
    if (strcmp(entry->path, path) == 0) {
      db = entry->db;
      pthread_mutex_unlock(&db_cache_mutex);
      return db;
    }
  }

  int rc = sqlite3_open(path, &db);
  if (rc == SQLITE_OK)
    rc = sqlite3_exec(db, "create table if not exists kvs "
                      "(address text primary key not null, payload text not null);",
                      NULL, NULL, NULL);
  if (rc != SQLITE_OK) {
    char message[1024];
    snprintf(message, sizeof(message), "SQLite open failed: %s", sqlite3_errmsg(db));
    sqlite3_close(db);
    pthread_mutex_unlock(&db_cache_mutex);
    caml_failwith(message);
  }

  cached_db *entry = malloc(sizeof(cached_db));
  if (entry == NULL) {
    sqlite3_close(db);
    pthread_mutex_unlock(&db_cache_mutex);
    caml_failwith("SQLite cache allocation failed");
  }
  entry->path = strdup(path);
  if (entry->path == NULL) {
    sqlite3_close(db);
    free(entry);
    pthread_mutex_unlock(&db_cache_mutex);
    caml_failwith("SQLite cache path allocation failed");
  }
  entry->db = db;
  entry->next = db_cache;
  db_cache = entry;
  pthread_mutex_unlock(&db_cache_mutex);
  return db;
}

static void close_db(sqlite3 *db)
{
  (void)db;
}

static void close_db_path(const char *path)
{
  pthread_mutex_lock(&db_cache_mutex);
  cached_db **cursor = &db_cache;
  while (*cursor != NULL) {
    cached_db *entry = *cursor;
    if (strcmp(entry->path, path) == 0) {
      *cursor = entry->next;
      pthread_mutex_unlock(&db_cache_mutex);
      sqlite3_close(entry->db);
      free(entry->path);
      free(entry);
      return;
    }
    cursor = &entry->next;
  }
  pthread_mutex_unlock(&db_cache_mutex);
}

static void exec_sql(sqlite3 *db, const char *sql)
{
  check_sqlite(db, sqlite3_exec(db, sql, NULL, NULL, NULL), sql);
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
  open_db(raw_path);
  CAMLreturn(Val_unit);
}

CAMLprim value datascript_sqlite_close(value raw_path)
{
  CAMLparam1(raw_path);
  close_db_path(String_val(raw_path));
  CAMLreturn(Val_unit);
}

CAMLprim value datascript_sqlite_compact(value raw_path)
{
  CAMLparam1(raw_path);
  sqlite3 *db = open_db(raw_path);
  ZSTD_CCtx *compressor = ZSTD_createCCtx();
  if (!compressor) caml_raise_out_of_memory();
  check_sqlite(db, sqlite3_create_function_v2(db, "ds_pack", 1, SQLITE_UTF8, compressor,
                                             pack_payload, NULL, NULL, free_compressor),
               "register SQLite compression");
  exec_sql(db, "update kvs set payload = ds_pack(payload) where typeof(payload) = 'text';");
  exec_sql(db, "vacuum;");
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

enum { MAX_WORKERS = 6, MAX_ROWS = 8192, BATCH_BYTES = 8 * 1024 * 1024 };

typedef struct {
  const char *address, *text;
  size_t size, compressed;
  char *buf;
} row;

typedef struct {
  row *start, *end;
} chunk;

static void *compress_chunk(void *arg)
{
  chunk *part = arg;
  ZSTD_CCtx *ctx = ZSTD_createCCtx();
  for (row *r = part->start; r < part->end; ++r)
    r->compressed = compress_payload(ctx, r->text, r->size, r->buf);
  ZSTD_freeCCtx(ctx);
  return NULL;
}

static void compress_rows(row *rows, int count)
{
  pthread_t threads[MAX_WORKERS];
  chunk parts[MAX_WORKERS];
  int started = 0;
  int workers = count < 256 ? 1 : MAX_WORKERS;
  for (int i = 0; i < workers; ++i) {
    parts[i].start = rows + count * i / workers;
    parts[i].end = rows + count * (i + 1) / workers;
    if (i == workers - 1 ||
        pthread_create(&threads[started], NULL, compress_chunk, &parts[i]) != 0)
      compress_chunk(&parts[i]);
    else
      ++started;
  }
  for (int i = 0; i < started; ++i) pthread_join(threads[i], NULL);
}

/* For SQLite adapters that own their schema and transaction. The scratch
   string can move during OCaml allocation, so only keep offsets across it. */
CAMLprim value datascript_sqlite_compress_content(value texts)
{
  CAMLparam1(texts);
  CAMLlocal4(result, scratch, frame, option);
  enum { CHUNK_ROWS = 300 };
  CAMLlocalN(inputs, CHUNK_ROWS);
  mlsize_t length = Wosize_val(texts);
  result = caml_alloc(length, 0);
  for (mlsize_t i = 0; i < length; ++i) Field(result, i) = Val_none;
  row rows[CHUNK_ROWS];
  for (mlsize_t start = 0; start < length;) {
    size_t bytes = 0;
    int count = 0;
    while (start + count < length && count < CHUNK_ROWS) {
      inputs[count] = Field(texts, start + count);
      size_t size = caml_string_length(inputs[count]);
      size_t capacity = compression_capacity(size);
      if (count && bytes + capacity > BATCH_BYTES) break;
      bytes += capacity;
      rows[count++].size = size;
    }
    if (bytes) {
      scratch = caml_alloc_string(bytes);
      size_t offset = 0;
      for (int i = 0; i < count; ++i) {
        rows[i].text = String_val(inputs[i]);
        rows[i].buf = (char *)Bytes_val(scratch) + offset;
        offset += compression_capacity(rows[i].size);
      }
      compress_rows(rows, count);
      offset = 0;
      for (int i = 0; i < count; ++i) {
        if (rows[i].compressed) {
          frame = caml_alloc_string(rows[i].compressed);
          memcpy(Bytes_val(frame), String_val(scratch) + offset, rows[i].compressed);
          option = make_some(frame);
          Store_field(result, start + i, option);
        }
        offset += compression_capacity(rows[i].size);
      }
    }
    start += count;
  }
  CAMLreturn(result);
}

/* Only the caller touches SQLite. It holds the OCaml runtime lock until
   all workers have joined and the statement has released its bindings. */
static int store_rows(sqlite3_stmt *stmt, value first, int count, size_t bytes)
{
  row *rows = malloc(sizeof(*rows) * count);
  char *buf = malloc(bytes ? bytes : 1);
  int rc = SQLITE_NOMEM;
  if (!rows || !buf) goto done;

  char *target = buf;
  for (int i = 0; i < count; ++i, first = Field(first, 1)) {
    value pair = Field(first, 0);
    value payload = Field(pair, 1);
    rows[i].address = String_val(Field(pair, 0));
    rows[i].text = String_val(payload);
    rows[i].size = caml_string_length(payload);
    rows[i].buf = target;
    target += compression_capacity(rows[i].size);
    rows[i].compressed = 0;
  }
  if (bytes) compress_rows(rows, count);
  for (int i = 0; i < count; ++i) {
    row *r = &rows[i];
    rc = sqlite3_bind_text(stmt, 1, r->address, -1, SQLITE_STATIC);
    if (rc != SQLITE_OK) break;
    rc = r->compressed
      ? sqlite3_bind_blob(stmt, 2, r->buf, r->compressed, SQLITE_STATIC)
      : sqlite3_bind_text64(stmt, 2, r->text, r->size, SQLITE_STATIC, SQLITE_UTF8);
    if (rc != SQLITE_OK || (rc = sqlite3_step(stmt)) != SQLITE_DONE) break;
    rc = sqlite3_reset(stmt);
    if (rc != SQLITE_OK) break;
  }
  sqlite3_clear_bindings(stmt);
done:
  free(rows);
  free(buf);
  return rc;
}

CAMLprim value datascript_sqlite_store(value raw_path, value raw_entries)
{
  CAMLparam2(raw_path, raw_entries);
  sqlite3 *db = open_db(raw_path);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "insert into kvs (address, payload) values (?, ?) "
                    "on conflict(address) do update set payload = excluded.payload "
                    "where kvs.payload is not excluded.payload;";

  exec_sql(db, "begin immediate transaction;");
  if (sqlite3_prepare_v2(db, sql, -1, &stmt, NULL) != SQLITE_OK) goto failed;
  value cursor = raw_entries;
  while (cursor != Val_emptylist) {
    value first = cursor;
    size_t bytes = 0;
    int count = 0;
    while (cursor != Val_emptylist && count < MAX_ROWS) {
      size_t capacity = compression_capacity(caml_string_length(Field(Field(cursor, 0), 1)));
      if (count && bytes + capacity > BATCH_BYTES) break;
      bytes += capacity;
      ++count;
      cursor = Field(cursor, 1);
    }
    int rc = store_rows(stmt, first, count, bytes);
    if (rc == SQLITE_NOMEM) {
      sqlite3_finalize(stmt);
      if (!sqlite3_get_autocommit(db)) exec_sql(db, "rollback;");
      caml_raise_out_of_memory();
    }
    if (rc != SQLITE_OK) goto failed;
  }

  sqlite3_finalize(stmt);
  stmt = NULL;
  if (sqlite3_exec(db, "commit;", NULL, NULL, NULL) != SQLITE_OK) goto failed;
  close_db(db);
  CAMLreturn(Val_unit);

failed:
  fail_batch(db, stmt, "storing");
}

CAMLprim value datascript_sqlite_restore(value raw_path, value raw_address)
{
  CAMLparam2(raw_path, raw_address);
  CAMLlocal2(payload, result);
  sqlite3 *db = open_db(raw_path);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "select payload from kvs where address = ?;";

  check_sqlite(db, sqlite3_prepare_v2(db, sql, -1, &stmt, NULL), sql);
  check_sqlite(db, sqlite3_bind_text(stmt, 1, String_val(raw_address), -1, SQLITE_TRANSIENT), sql);

  int rc = sqlite3_step(stmt);
  if (rc == SQLITE_ROW) {
    payload = read_payload(stmt);
    result = make_some(payload);
  } else if (rc == SQLITE_DONE) {
    result = Val_none;
  } else {
    sqlite3_finalize(stmt);
    fail_sqlite(db, sql);
  }

  sqlite3_finalize(stmt);
  close_db(db);
  CAMLreturn(result);
}

CAMLprim value datascript_sqlite_list_addresses(value raw_path)
{
  CAMLparam1(raw_path);
  CAMLlocal3(result, cell, address);
  sqlite3 *db = open_db(raw_path);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "select address from kvs order by address desc;";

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
  close_db(db);
  CAMLreturn(result);
}

CAMLprim value datascript_sqlite_delete(value raw_path, value raw_addresses)
{
  CAMLparam2(raw_path, raw_addresses);
  if (raw_addresses == Val_emptylist) CAMLreturn(Val_unit);

  sqlite3 *db = open_db(raw_path);
  sqlite3_stmt *stmt = NULL;
  const char *sql = "delete from kvs where address = ?;";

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
  close_db(db);
  CAMLreturn(Val_unit);

failed:
  fail_batch(db, stmt, "deleting");
}

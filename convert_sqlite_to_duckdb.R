# convert_sqlite_to_duckdb.R

library(DBI)
library(RSQLite)
library(duckdb)

# Paths
sqlite_path <- "data/auctions.sqlite"
duckdb_path <- "data/auctions.duckdb"

# Connect to SQLite
sqlite_con <- dbConnect(RSQLite::SQLite(), sqlite_path)

# Read all tables into memory
bids_tbl     <- dbReadTable(sqlite_con, "bids")
auctions_tbl <- dbReadTable(sqlite_con, "auctions")
items_tbl    <- dbReadTable(sqlite_con, "items")
users_tbl    <- dbReadTable(sqlite_con, "users")
orders_tbl   <- dbReadTable(sqlite_con, "orders")

# Disconnect from SQLite
dbDisconnect(sqlite_con)

# Connect to DuckDB
duck_con <- dbConnect(duckdb::duckdb(), duckdb_path, read_only = FALSE)

# Write tables to DuckDB (overwrite if they exist)
dbWriteTable(duck_con, "bids",     bids_tbl, overwrite = TRUE)
dbWriteTable(duck_con, "auctions", auctions_tbl, overwrite = TRUE)
dbWriteTable(duck_con, "items",    items_tbl, overwrite = TRUE)
dbWriteTable(duck_con, "users",    users_tbl, overwrite = TRUE)
dbWriteTable(duck_con, "orders",   orders_tbl, overwrite = TRUE)

# Disconnect safely
dbDisconnect(duck_con, shutdown = TRUE)

message("✅ SQLite successfully converted to DuckDB!")
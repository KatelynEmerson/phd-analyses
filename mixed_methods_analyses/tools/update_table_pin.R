# Record a hash of the note table as UTF-8 CSV (see parquet_contents_sha256),
# not the parquet file bytes and not serialize().
# Run from the mixed_methods_analyses root after you rebuild that table and mean
# to analyse the new rows:
#   Rscript tools/update_table_pin.R

source("tools/pins.R")

root <- score_expression_root()
digest <- write_table_pin(root)
message("parquet_sha256: ", digest)
message("Wrote ", TABLE_PIN_PATH)

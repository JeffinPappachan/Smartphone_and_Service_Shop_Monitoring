# model_cache_utils.R
library(jsonlite)

MODEL_DIR <- "models"

save_model_with_metadata <- function(model, name, metadata) {
  dir.create(MODEL_DIR, showWarnings = FALSE)
  model_path <- file.path(MODEL_DIR, paste0(name, ".keras"))
  # save model
  model |> save_model(model_path)
  # save metadata
  meta_path <- file.path(MODEL_DIR, paste0(name, "_metadata.rds"))
  saveRDS(metadata, meta_path)
  list(model_path = model_path, meta_path = meta_path)
}

load_model_metadata <- function(name) {
  meta_path <- file.path(MODEL_DIR, paste0(name, "_metadata.rds"))
  if (!file.exists(meta_path)) return(NULL)
  readRDS(meta_path)
}

list_cached_models <- function() {
  files <- list.files(MODEL_DIR, pattern = "_metadata.rds", full.names = FALSE)
  gsub("_metadata.rds$", "", files)
}

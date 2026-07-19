# =============================================================================
# fct_routing.R -- localhost-only OSRM routing helpers
# =============================================================================
#
# Purpose : Every routed travel time in the paper is computed by a LOCAL OSRM
#           server so that no restricted child coordinate ever leaves the secure
#           environment. These helpers enforce that (assert_local_osrm), query
#           the OSRM table service in <=100-location blocks, and maintain a
#           resumable, fingerprinted on-disk cache so a long routing job can be
#           interrupted and restarted without re-querying completed blocks.
#
# Paper   : Lee (2026), routing infrastructure (OSM Appendix C).
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
#
# SECURITY : assert_local_osrm() refuses any base_url that is not 127.0.0.1 /
#            localhost. Do NOT route restricted coordinates through a public
#            OSRM endpoint; that would disclose home locations.
#
# Contents:
#   `%||%`             null/empty coalescing operator
#   atomic_save_rds()  crash-safe cache write (temp file + rename)
#   assert_local_osrm()enforce localhost + health-check the server
#   osrm_table_matrix()one OSRM /table request (durations + distances)
#   route_cached_block()route one block, using/validating the on-disk cache
#   make_block_tasks() split an OxD problem into <=50x50 cache-keyed blocks
# =============================================================================

#' Return `y` when `x` is NULL or empty, else `x`.
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

#' Write an .rds cache atomically (temp file + rename).
#'
#' Guards the routing cache against corruption if the process dies mid-write:
#' the object is serialised to a pid-tagged temp file and only then renamed into
#' place. A failed rename is a hard error.
#' @param object Object to serialise.
#' @param path Destination path.
#' @param compress Passed to saveRDS().
#' @return `path`, invisibly.
atomic_save_rds <- function(object, path, compress = TRUE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(object, temporary, compress = compress, version = 3)
  if (!file.rename(temporary, path)) {
    stop("Could not atomically write routing cache.", call. = FALSE)
  }
  invisible(path)
}

#' Enforce a local OSRM endpoint and health-check it.
#'
#' Rejects any non-localhost base_url, then confirms the server answers a
#' nearest-service probe with code "Ok". This is the guard that keeps restricted
#' coordinates on the local machine.
#' @param base_url OSRM base URL (must be http://127.0.0.1[:port] or localhost).
#' @return TRUE invisibly when the local server is healthy; otherwise stops.
assert_local_osrm <- function(base_url) {
  local_pattern <- "^http://(127\\.0\\.0\\.1|localhost)(:[0-9]+)?/?$"
  if (!grepl(local_pattern, base_url)) {
    stop("Restricted coordinates may only be routed through localhost.",
         call. = FALSE)
  }
  health_url <- paste0(
    sub("/$", "", base_url),
    "/nearest/v1/driving/-86.3000,32.3777?number=1"
  )
  response <- tryCatch(curl::curl_fetch_memory(health_url), error = identity)
  if (inherits(response, "error") || response$status_code != 200L) {
    stop("Local OSRM health check failed.", call. = FALSE)
  }
  parsed <- jsonlite::fromJSON(rawToChar(response$content), simplifyVector = TRUE)
  if (!identical(parsed$code, "Ok")) {
    stop("Local OSRM health response is not Ok.", call. = FALSE)
  }
  invisible(TRUE)
}

#' One OSRM /table request: origin-by-destination durations and distances.
#'
#' The OSRM table service caps a request at 100 total locations, so callers
#' must block the problem (see make_block_tasks). Retries up to `max_attempts`
#' with linear backoff on transient failures; a persistent failure is fatal.
#' @param origin_xy,destination_xy Two-column (lon, lat) matrices/data frames.
#' @param base_url Local OSRM base URL.
#' @param max_attempts Retry budget for transient errors.
#' @return list(durations_s, distances_m, attempts).
osrm_table_matrix <- function(origin_xy, destination_xy, base_url,
                              max_attempts = 4L) {
  if (nrow(origin_xy) + nrow(destination_xy) > 100L) {
    stop("OSRM table request exceeds the fixed 100-location server limit.",
         call. = FALSE)
  }
  coordinates <- rbind(origin_xy, destination_xy)
  coordinate_text <- apply(
    coordinates, 1L,
    function(value) sprintf("%.7f,%.7f", value[[1]], value[[2]])
  )
  n_origins <- nrow(origin_xy)
  n_destinations <- nrow(destination_xy)
  sources <- seq_len(n_origins) - 1L
  destinations <- n_origins + seq_len(n_destinations) - 1L
  request_url <- paste0(
    sub("/$", "", base_url), "/table/v1/driving/",
    paste(coordinate_text, collapse = ";"),
    "?sources=", paste(sources, collapse = ";"),
    "&destinations=", paste(destinations, collapse = ";"),
    "&annotations=duration,distance"
  )

  last_error <- "unknown"
  for (attempt in seq_len(max_attempts)) {
    response <- tryCatch(curl::curl_fetch_memory(request_url), error = identity)
    if (!inherits(response, "error") && response$status_code == 200L) {
      parsed <- tryCatch(
        jsonlite::fromJSON(rawToChar(response$content), simplifyVector = TRUE,
                           simplifyMatrix = TRUE),
        error = identity
      )
      if (!inherits(parsed, "error") && identical(parsed$code, "Ok")) {
        durations <- matrix(
          as.numeric(parsed$durations), nrow = n_origins,
          ncol = n_destinations
        )
        distances <- matrix(
          as.numeric(parsed$distances), nrow = n_origins,
          ncol = n_destinations
        )
        return(list(
          durations_s = durations,
          distances_m = distances,
          attempts = attempt
        ))
      }
      last_error <- "invalid JSON or OSRM response code"
    } else {
      last_error <- if (inherits(response, "error")) {
        "local connection error"
      } else paste0("HTTP ", response$status_code)
    }
    Sys.sleep(0.2 * attempt)
  }
  stop("OSRM table request failed after retries: ", last_error, call. = FALSE)
}

#' Route one block, reusing a fingerprint-validated cache when present.
#'
#' If the block's cache file exists it must match the current graph fingerprint
#' and the exact origin/destination indices, or it is treated as stale/corrupt
#' and the run stops (rather than silently mixing incompatible caches -- the bug
#' that forced the parallel routing implementation to be discarded; see OSM C).
#' @param task One element of make_block_tasks().
#' @param origin_xy,destination_xy Full coordinate matrices.
#' @param base_url Local OSRM base URL.
#' @param fingerprint Graph/version fingerprint stored with each cache block.
#' @return The cached/computed block list, with a `cache_hit` flag.
route_cached_block <- function(task, origin_xy, destination_xy, base_url,
                               fingerprint) {
  cached <- NULL
  cache_hit <- FALSE
  if (file.exists(task$cache_path)) {
    cached <- tryCatch(readRDS(task$cache_path), error = function(e) NULL)
    cache_hit <- !is.null(cached) &&
      identical(cached$fingerprint, fingerprint) &&
      identical(cached$origin_index, task$origin_index) &&
      identical(cached$destination_index, task$destination_index) &&
      identical(dim(cached$durations_s),
                c(length(task$origin_index), length(task$destination_index)))
    if (!cache_hit) {
      stop("Routing cache is stale or corrupt; remove the Step 1.4 cache.",
           call. = FALSE)
    }
  }
  if (!cache_hit) {
    result <- osrm_table_matrix(
      origin_xy[task$origin_index, , drop = FALSE],
      destination_xy[task$destination_index, , drop = FALSE],
      base_url = base_url
    )
    cached <- c(
      list(
        fingerprint = fingerprint,
        origin_index = task$origin_index,
        destination_index = task$destination_index
      ),
      result
    )
    atomic_save_rds(cached, task$cache_path, compress = TRUE)
  }
  cached$cache_hit <- cache_hit
  cached
}

#' Split an origins-by-destinations problem into cache-keyed blocks.
#'
#' Each block is at most `origin_block_size` x `destination_block_size` (default
#' 50x50 = 100 locations, the OSRM table ceiling) and carries a deterministic
#' cache path `chunk_o###_d###.rds`, so a resumed run finds completed blocks.
#' @param n_origins,n_destinations Problem dimensions.
#' @param cache_dir Directory for the block cache files.
#' @param origin_block_size,destination_block_size Block dimensions.
#' @return A list of task descriptors for route_cached_block().
make_block_tasks <- function(n_origins, n_destinations, cache_dir,
                             origin_block_size = 50L,
                             destination_block_size = 50L) {
  origin_blocks <- split(
    seq_len(n_origins), ceiling(seq_len(n_origins) / origin_block_size)
  )
  destination_blocks <- split(
    seq_len(n_destinations),
    ceiling(seq_len(n_destinations) / destination_block_size)
  )
  tasks <- vector("list", length(origin_blocks) * length(destination_blocks))
  cursor <- 0L
  for (origin_number in seq_along(origin_blocks)) {
    for (destination_number in seq_along(destination_blocks)) {
      cursor <- cursor + 1L
      tasks[[cursor]] <- list(
        origin_index = origin_blocks[[origin_number]],
        destination_index = destination_blocks[[destination_number]],
        origin_block = origin_number,
        destination_block = destination_number,
        cache_path = file.path(
          cache_dir,
          sprintf("chunk_o%03d_d%03d.rds", origin_number, destination_number)
        )
      )
    }
  }
  tasks
}

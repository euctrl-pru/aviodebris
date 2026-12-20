#' assign H3 cell index at specified resolution to all trajectory point
#'
#' Keep only the points of `day` within the BBOX of the study.
#' Uses DuckDB with the H3 community extension, loaded from
#' the `DUCKDB_EXTENSION_DIR` environment variable (default `~/.duckdb/extensions`).
#'
#' @param day the date for the trajectories, it refers to the relevant
#'            parquet file in `data/trajectories_<YYYY-MM-DD>_resampled_<interval>s.parquet`
#' @param resolution the H3 resolution
#' @param interval resampling interval
#' @param bbox a bounding box with names `xmin`, `xmax`, `ymin` and `ymax`
#'
#' @export
#'
#' @returns (invisibly) the trajectory points of `day` within `bbox` with added `cell`
#'   and `h3_resolution` columns. Called for its side effect of writing
#'   `data/trajectories_<YYYY-MM-DD>_resampled_<interval>s_bbox_res_<resolution>.parquet`.
#'
hexagonize_traffic <- function(
  day,
  resolution = 3L,
  interval = 30L,
  bbox = c(xmin = -40.01297, ymin = 16.99059, xmax = 46.76206, ymax = 82.00901)
) {
  date <- day |> lubridate::as_date() |> format("%Y-%m-%d")
  xmin <- bbox["xmin"] |> unname()
  xmax <- bbox["xmax"] |> unname()
  ymin <- bbox["ymin"] |> unname()
  ymax <- bbox["ymax"] |> unname()

  fn_in <- "trajectories_{date}_resampled_{interval}s.parquet" |>
    stringr::str_glue()
  fn_out <- "trajectories_{date}_resampled_{interval}s_bbox_res_{resolution}.parquet" |>
    stringr::str_glue()

  path_in <- here::here("data", fn_in)
  path_out <- here::here("data", fn_out)

  withr::local_envvar(c(TZ = "UTC", ORA_SDTZ = "UTC"))
  con <- withr::local_db_connection(DBI::dbConnect(
    duckdb::duckdb(),
    path = ":memory:"
  ))

  ext_dir <- Sys.getenv("DUCKDB_EXTENSION_DIR", "~/.duckdb/extensions")
  DBI::dbExecute(
    con,
    stringr::str_glue("SET extension_directory = '{ext_dir}';")
  )
  DBI::dbExecute(con, "SET TimeZone = 'UTC';")
  DBI::dbExecute(con, "LOAD H3;")
  # fmt: skip
  query <- stringr::str_glue("
    COPY(
      SELECT
        *,
        h3_h3_to_string(h3_latlng_to_cell(latitude, longitude, {resolution})) AS cell,
        CAST({resolution} AS INTEGER) AS h3_resolution
      FROM
        '{path_in}'
      WHERE
        ({xmin} <= longitude AND longitude <= {xmax})
        AND ({ymin} <= latitude AND latitude <= {ymax})
        AND CAST(timestamp AS DATE) = DATE '{date}'
    )
    TO
      '{path_out}'
    (FORMAT 'parquet')
    ;")
  DBI::dbExecute(con, query)

  invisible(arrow::read_parquet(path_out))
}

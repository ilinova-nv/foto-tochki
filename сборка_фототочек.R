# Photo GPS -> map. Reads only folders that do not already have a file in MSU/points.
options(warn = 1, stringsAsFactors = FALSE)
Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools")

suppressPackageStartupMessages({
  library(exifr)
  library(sf)
  library(dplyr)
  library(leaflet)
  library(htmltools)
  library(htmlwidgets)
  library(openxlsx)
})

out_dir <- "C:/Users/ZEPHYR~1/DOCUME~1/87E7~1/_BE07~1"
root <- "D:/iphone_12"
part_dir <- file.path(out_dir, "po_papkam")
dir.create(part_dir, recursive = TRUE, showWarnings = FALSE)

np <- function(...) enc2native(file.path(...))
stamp <- function() format(Sys.time(), "%H:%M:%S")
say <- function(...) {
  cat(stamp(), ..., "\n")
  flush.console()
}

unlink(np(out_dir, "smoke.gpkg"), force = TRUE)
unlink(np(out_dir, "smoke.html"), force = TRUE)
unlink(np(out_dir, "smoke.xlsx"), force = TRUE)
unlink(np(out_dir, "smoke_files"), recursive = TRUE, force = TRUE)
unlink(np(out_dir, "проверка_имени.txt"), force = TRUE)
unlink(np(out_dir, "проверка_имени.xlsx"), force = TRUE)

skip <- c(
  paste0(122:149, "APPLE"),
  paste0(151:155, "APPLE"),
  "202204__", "202205__", "202206__", "202207__", "202208__", "202209__",
  "202210__", "202210_a", "202211__", "202212__",
  "202301__", "202302__", "202303__", "202304__", "202305__", "202306__", "202307__",
  "202308__", "202308_a", "202308_b", "202309__",
  "202310__", "202311__", "202311_a", "202312__",
  "202401_a", "202402__",
  "202405__", "202405_c", "202406__", "202407__", "202408__", "202409__",
  "202410__", "202411__",
  "202503__", "202504__"
)

all_top <- list.dirs(root, full.names = TRUE, recursive = FALSE)
all_top <- gsub("\\\\", "/", all_top)
nms <- basename(all_top)
monthish <- grepl("^20\\d{4}(__|_[a-k])$", nms)
apple <- nms %in% c("120APPLE", "121APPLE", "150APPLE", "156APPLE")
napoli <- nms == "Napoli_2024"
take <- (monthish | apple | napoli) & !(nms %in% skip)

jobs <- data.frame(
  label = c(nms[take], "202404_b"),
  path = c(all_top[take], "D:/iphone_12/202307__/202404_b"),
  stringsAsFactors = FALSE
)
jobs <- jobs[order(jobs$label), ]
jobs <- jobs[!duplicated(jobs$path), ]
say("Folders to read:", nrow(jobs))

TAGS <- c(
  "DateTimeOriginal", "GPSLatitude", "GPSLongitude",
  "GPSLatitudeRef", "GPSLongitudeRef"
)

num_col <- function(df, name) {
  if (is.null(df) || !nrow(df) || !(name %in% names(df))) {
    return(rep(NA_real_, if (is.null(df)) 0 else nrow(df)))
  }
  suppressWarnings(as.numeric(df[[name]]))
}
chr_col <- function(df, name) {
  if (is.null(df) || !nrow(df) || !(name %in% names(df))) {
    return(rep(NA_character_, if (is.null(df)) 0 else nrow(df)))
  }
  as.character(df[[name]])
}

read_chunk <- function(files) {
  tryCatch(
    read_exif(files, tags = TAGS),
    error = function(e) {
      say("    chunk failed, file by file:", conditionMessage(e))
      rows <- lapply(files, function(f) {
        tryCatch(read_exif(f, tags = TAGS), error = function(e2) NULL)
      })
      rows <- rows[!vapply(rows, is.null, logical(1))]
      if (!length(rows)) return(NULL)
      bind_rows(rows)
    }
  )
}

empty_pts <- function() {
  data.frame(
    FolderName = character(), PhotoIndex = integer(),
    Latitude = numeric(), Longitude = numeric(),
    DateTaken = character(), FileName = character(),
    SourceFolder = character(), Origin = character(),
    stringsAsFactors = FALSE
  )
}

extract_job <- function(label, path) {
  safe <- gsub("[^A-Za-z0-9]+", "_", label)
  rds <- file.path(part_dir, paste0(safe, ".rds"))
  meta_rds <- file.path(part_dir, paste0(safe, ".meta.rds"))
  if (file.exists(meta_rds) && file.exists(rds)) {
    meta <- readRDS(meta_rds)
    say("already done", label, "gps", meta$n_gps)
    return(meta)
  }
  files <- list.files(path, pattern = "\\.(jpg|jpeg)$", ignore.case = TRUE,
                      full.names = TRUE, recursive = TRUE)
  say("START", label, "files", length(files))
  if (!length(files)) {
    meta <- list(label = label, path = path, n_files = 0, n_gps = 0, n_no_gps = 0)
    saveRDS(empty_pts(), rds)
    saveRDS(meta, meta_rds)
    return(meta)
  }
  chunks <- split(files, ceiling(seq_along(files) / 250))
  parts <- vector("list", length(chunks))
  for (i in seq_along(chunks)) {
    parts[[i]] <- read_chunk(chunks[[i]])
    if (i %% 5 == 0 || i == length(chunks)) {
      say("  ", label, "chunk", i, "/", length(chunks))
    }
  }
  parts <- parts[!vapply(parts, is.null, logical(1))]
  meta_n <- if (length(parts)) bind_rows(parts) else NULL
  if (is.null(meta_n) || !nrow(meta_n)) {
    meta <- list(label = label, path = path, n_files = length(files), n_gps = 0, n_no_gps = length(files))
    saveRDS(empty_pts(), rds)
    saveRDS(meta, meta_rds)
    say("DONE", label, "no exif rows")
    return(meta)
  }
  lat <- num_col(meta_n, "GPSLatitude")
  lon <- num_col(meta_n, "GPSLongitude")
  latref <- chr_col(meta_n, "GPSLatitudeRef")
  lonref <- chr_col(meta_n, "GPSLongitudeRef")
  flip_s <- !is.na(latref) & toupper(latref) == "S" & !is.na(lat) & lat > 0
  flip_w <- !is.na(lonref) & toupper(lonref) == "W" & !is.na(lon) & lon > 0
  lat[flip_s] <- -lat[flip_s]
  lon[flip_w] <- -lon[flip_w]
  dt <- chr_col(meta_n, "DateTimeOriginal")
  src <- if ("SourceFile" %in% names(meta_n)) as.character(meta_n$SourceFile) else rep(NA_character_, nrow(meta_n))
  ok <- !is.na(lat) & !is.na(lon) & is.finite(lat) & is.finite(lon)
  ok <- ok & lat >= -90 & lat <= 90 & lon >= -180 & lon <= 180
  ok <- ok & !(abs(lat) < 1e-4 & abs(lon) < 1e-4)
  if (!any(ok)) {
    pts <- empty_pts()
  } else {
    norm <- function(z) tolower(gsub("\\\\", "/", z))
    idx <- match(norm(src), norm(files))
    pts <- data.frame(
      FolderName = label,
      PhotoIndex = idx[ok],
      Latitude = lat[ok],
      Longitude = lon[ok],
      DateTaken = dt[ok],
      FileName = basename(src[ok]),
      SourceFolder = label,
      Origin = "new",
      stringsAsFactors = FALSE
    )
  }
  saveRDS(pts, rds)
  meta <- list(
    label = label, path = path, n_files = length(files),
    n_gps = nrow(pts), n_no_gps = length(files) - nrow(pts)
  )
  saveRDS(meta, meta_rds)
  gpkg <- np(part_dir, paste0(safe, ".gpkg"))
  if (nrow(pts)) {
    g <- st_as_sf(pts, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)
    st_write(g, gpkg, delete_dsn = TRUE, quiet = TRUE)
  }
  say("DONE", label, "gps", nrow(pts), "of", length(files))
  meta
}

metas <- vector("list", nrow(jobs))
for (i in seq_len(nrow(jobs))) {
  say("job", i, "/", nrow(jobs))
  metas[[i]] <- tryCatch(
    extract_job(jobs$label[i], jobs$path[i]),
    error = function(e) {
      say("FAIL", jobs$label[i], conditionMessage(e))
      list(label = jobs$label[i], path = jobs$path[i], n_files = NA, n_gps = NA, n_no_gps = NA, error = conditionMessage(e))
    }
  )
}
or_na <- function(x) if (is.null(x) || length(x) == 0) NA else x
meta_df <- bind_rows(lapply(metas, function(m) {
  data.frame(
    label = m$label, path = if (is.null(m$path)) "" else m$path,
    n_files = or_na(m$n_files), n_gps = or_na(m$n_gps), n_no_gps = or_na(m$n_no_gps),
    error = if (is.null(m$error)) "" else m$error,
    stringsAsFactors = FALSE
  )
}))

new_list <- lapply(jobs$label, function(label) {
  safe <- gsub("[^A-Za-z0-9]+", "_", label)
  rds <- file.path(part_dir, paste0(safe, ".rds"))
  if (!file.exists(rds)) return(NULL)
  x <- readRDS(rds)
  if (!nrow(x)) return(NULL)
  x
})
new_pts <- bind_rows(new_list)
if (is.null(new_pts) || !nrow(new_pts)) new_pts <- empty_pts()
say("New GPS rows before dedup:", nrow(new_pts))
saveRDS(new_pts, file.path(part_dir, "all_new_raw.rds"))

read_old <- function(path) {
  x <- tryCatch(st_read(path, quiet = TRUE), error = function(e) NULL)
  if (is.null(x) || !nrow(x)) return(NULL)
  if (is.na(st_crs(x))) st_crs(x) <- 4326
  epsg <- tryCatch(st_crs(x)$epsg, error = function(e) NA)
  if (!is.na(epsg) && epsg != 4326) x <- st_transform(x, 4326)
  xy <- st_coordinates(x)
  if (nrow(xy) != nrow(x)) {
    say("skip geometry mismatch", basename(path))
    return(NULL)
  }
  lon <- xy[, 1]
  lat <- xy[, 2]
  dt <- if ("DateTaken" %in% names(x)) as.character(x$DateTaken) else rep(NA_character_, nrow(x))
  bn <- basename(path)
  pretty <- sub("\\.(gpkg|shp)$", "", bn, ignore.case = TRUE)
  pretty <- sub("^coordinates_with_date_", "", pretty)
  if (pretty == "coordinates") pretty <- "ранний файл без даты"
  data.frame(
    FolderName = pretty,
    PhotoIndex = if ("PhotoIndex" %in% names(x)) suppressWarnings(as.integer(x$PhotoIndex)) else rep(NA_integer_, nrow(x)),
    Latitude = lat,
    Longitude = lon,
    DateTaken = dt,
    FileName = NA_character_,
    SourceFolder = pretty,
    Origin = "old",
    stringsAsFactors = FALSE
  )
}

old_dir <- "C:/Users/Zephyrus G14/Documents/MSU/points"
old_files <- list.files(old_dir, pattern = "coordinates", full.names = TRUE)
old_files <- old_files[grepl("\\.(shp|gpkg)$", old_files, ignore.case = TRUE)]
say("Old coordinate files:", length(old_files))
old_pts <- bind_rows(lapply(old_files, read_old))
if (is.null(old_pts)) old_pts <- empty_pts()
say("Old rows raw:", nrow(old_pts))

clean_date <- function(dt) {
  dt <- as.character(dt)
  dt[is.na(dt) | !nzchar(dt) | dt == "0" | grepl("^0000", dt)] <- NA_character_
  parsed <- as.POSIXct(dt, format = "%Y:%m:%d %H:%M:%S", tz = "UTC")
  bad <- is.na(parsed) & !is.na(dt)
  if (any(bad)) {
    parsed2 <- as.POSIXct(dt[bad], format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
    ok2 <- !is.na(parsed2)
    if (any(ok2)) dt[which(bad)[ok2]] <- format(parsed2[ok2], "%Y:%m:%d %H:%M:%S", tz = "UTC")
    if (any(!ok2)) dt[which(bad)[!ok2]] <- NA_character_
  }
  dt
}
valid_xy <- function(df) {
  ok <- !is.na(df$Latitude) & !is.na(df$Longitude)
  ok <- ok & is.finite(df$Latitude) & is.finite(df$Longitude)
  ok <- ok & df$Latitude >= -90 & df$Latitude <= 90 & df$Longitude >= -180 & df$Longitude <= 180
  ok <- ok & !(abs(df$Latitude) < 1e-4 & abs(df$Longitude) < 1e-4)
  df[ok, , drop = FALSE]
}
r5 <- function(x) sprintf("%.5f", round(x, 5))
key_dt <- function(df) paste(r5(df$Longitude), r5(df$Latitude), df$DateTaken, sep = "|")
key_xy <- function(df) paste(r5(df$Longitude), r5(df$Latitude), sep = "|")

old_pts <- valid_xy(old_pts)
new_pts <- valid_xy(new_pts)
old_pts$DateTaken <- clean_date(old_pts$DateTaken)
new_pts$DateTaken <- clean_date(new_pts$DateTaken)
say("After coord filter old", nrow(old_pts), "new", nrow(new_pts))

old_dated <- old_pts[!is.na(old_pts$DateTaken), , drop = FALSE]
old_undated <- old_pts[is.na(old_pts$DateTaken), , drop = FALSE]
old_dated <- old_dated[!duplicated(key_dt(old_dated)), , drop = FALSE]
say("Old unique dated", nrow(old_dated), "undated raw", nrow(old_undated))

new_dated <- new_pts[!is.na(new_pts$DateTaken), , drop = FALSE]
new_undated <- new_pts[is.na(new_pts$DateTaken), , drop = FALSE]
dup_old <- key_dt(new_dated) %in% key_dt(old_dated)
say("New dated dropped as already present:", sum(dup_old), "of", nrow(new_dated))
new_dated <- new_dated[!dup_old, , drop = FALSE]
new_dated <- new_dated[!duplicated(key_dt(new_dated)), , drop = FALSE]

all_dated <- bind_rows(old_dated, new_dated)
dated_xy <- key_xy(all_dated)
old_undated <- old_undated[!key_xy(old_undated) %in% dated_xy, , drop = FALSE]
old_undated <- old_undated[!duplicated(key_xy(old_undated)), , drop = FALSE]
new_undated <- new_undated[!key_xy(new_undated) %in% c(dated_xy, key_xy(old_undated)), , drop = FALSE]
new_undated <- new_undated[!duplicated(key_xy(new_undated)), , drop = FALSE]
say("Undated kept old", nrow(old_undated), "new", nrow(new_undated))

final <- bind_rows(all_dated, old_undated, new_undated)
say("FINAL points", nrow(final), "of which new", sum(final$Origin == "new"))
saveRDS(final, file.path(part_dir, "final_points.rds"))

write_gpkg <- function(df, filename) {
  if (!nrow(df)) return(invisible())
  g <- st_as_sf(df, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)
  st_write(g, np(out_dir, filename), delete_dsn = TRUE, quiet = TRUE)
}
write_gpkg(final, "все_точки.gpkg")
write_gpkg(final[final$Origin == "new", , drop = FALSE], "новые_точки.gpkg")
say("gpkg saved")

# ---- month table ----
parsed <- as.POSIXct(final$DateTaken, format = "%Y:%m:%d %H:%M:%S", tz = "UTC")
final$Year <- format(parsed, "%Y")
final$Year[is.na(parsed)] <- "без даты"
final$ym <- format(parsed, "%Y-%m")

month_from_label <- function(label) {
  m <- regexpr("20\\d{4}", label)
  if (m[1] < 1) return(NA_character_)
  s <- substr(label, m[1], m[1] + attr(m, "match.length") - 1)
  paste0(substr(s, 1, 4), "-", substr(s, 5, 6))
}
folder_months <- unique(na.omit(c(month_from_label(nms), month_from_label(jobs$label))))
zero_gps <- meta_df$label[!is.na(meta_df$n_gps) & meta_df$n_gps == 0]
zero_gps_months <- unique(na.omit(month_from_label(zero_gps)))

ru_mon <- c("январь", "февраль", "март", "апрель", "май", "июнь",
            "июль", "август", "сентябрь", "октябрь", "ноябрь", "декабрь")

grid_start <- as.Date("2020-05-01")
grid_end <- as.Date("2026-12-01")
max_data <- suppressWarnings(max(as.Date(paste0(na.omit(final$ym), "-01")), na.rm = TRUE))
if (is.finite(max_data) && max_data > grid_end) grid_end <- max_data
grid <- seq(grid_start, grid_end, by = "month")
early <- sort(unique(final$ym[!is.na(final$ym) & final$ym < "2020-05"]))
grid_ym <- c(early, format(grid, "%Y-%m"))

month_rows <- lapply(grid_ym, function(ym) {
  sub <- final[!is.na(final$ym) & final$ym == ym, , drop = FALSE]
  n_old <- sum(sub$Origin == "old")
  n_new <- sum(sub$Origin == "new")
  n <- nrow(sub)
  if (n == 0) status <- "нет точек"
  else if (n_old > 0 && n_new == 0) status <- "уже было"
  else if (n_old == 0 && n_new > 0) status <- "добавлено сейчас"
  else status <- "дополнено"
  comment <- ""
  if (ym %in% zero_gps_months && n == 0) {
    comment <- "папка в архиве есть, GPS в фотографиях нет"
  } else if (ym %in% zero_gps_months && n > 0) {
    comment <- "отдельная папка этого месяца без GPS, точки взяты из другой обработки"
  } else if (n == 0 && !(ym %in% folder_months)) {
    comment <- "папки за этот месяц в iphone_12 нет"
  } else if (n == 0 && ym %in% folder_months) {
    comment <- "папка есть, точек с координатами нет"
  }
  psub <- parsed[!is.na(final$ym) & final$ym == ym]
  first <- if (length(psub)) format(min(psub), "%Y-%m-%d %H:%M") else ""
  last <- if (length(psub)) format(max(psub), "%Y-%m-%d %H:%M") else ""
  mon_n <- as.integer(substr(ym, 6, 7))
  data.frame(
    Год = substr(ym, 1, 4),
    Месяц = ru_mon[mon_n],
    Год_месяц = ym,
    Точек_уже_было = n_old,
    Точек_добавлено = n_new,
    Точек_всего = n,
    Статус = status,
    Первая_съёмка = first,
    Последняя_съёмка = last,
    Комментарий = comment,
    stringsAsFactors = FALSE
  )
})
months <- bind_rows(month_rows)
undated_n <- sum(final$Year == "без даты")
undated_old <- sum(final$Year == "без даты" & final$Origin == "old")
undated_new <- sum(final$Year == "без даты" & final$Origin == "new")
months <- bind_rows(months, data.frame(
  Год = "", Месяц = "без даты съёмки", Год_месяц = "",
  Точек_уже_было = undated_old, Точек_добавлено = undated_new,
  Точек_всего = undated_n,
  Статус = if (undated_n == 0) "нет точек" else if (undated_new == 0) "уже было" else if (undated_old == 0) "добавлено сейчас" else "дополнено",
  Первая_съёмка = "", Последняя_съёмка = "",
  Комментарий = "в файле coordinates.shp и в снимках без DateTimeOriginal",
  stringsAsFactors = FALSE
))

skipped_df <- data.frame(
  Папка = sort(unique(nms[nms %in% skip])),
  Решение = "уже было в points, повторно не читала",
  Файлов_JPG = NA_integer_,
  С_GPS = NA_integer_,
  Без_GPS = NA_integer_,
  Новых_уникальных = NA_integer_,
  Комментарий = "готовый файл coordinates* в Documents/MSU/points",
  stringsAsFactors = FALSE
)
scanned_df <- data.frame(
  Папка = meta_df$label,
  Решение = "прочитана сейчас",
  Файлов_JPG = meta_df$n_files,
  С_GPS = meta_df$n_gps,
  Без_GPS = meta_df$n_no_gps,
  Новых_уникальных = 0L,
  Комментарий = ifelse(nzchar(meta_df$error), meta_df$error, ""),
  stringsAsFactors = FALSE
)
if (any(final$Origin == "new")) {
  tab <- table(final$SourceFolder[final$Origin == "new"])
  scanned_df$Новых_уникальных <- as.integer(tab[as.character(scanned_df$Папка)])
  scanned_df$Новых_уникальных[is.na(scanned_df$Новых_уникальных)] <- 0L
}
folders_sheet <- bind_rows(scanned_df, skipped_df)

summary_sheet <- data.frame(
  Показатель = c(
    "Точек в старых файлах points, сырых",
    "Старых уникальных с датой",
    "Старых без даты, оставленных на карте",
    "Новых с GPS до удаления повторов",
    "Новых датированных, которые уже были",
    "Новых уникальных на карте",
    "Всего точек на карте"
  ),
  Значение = c(
    nrow(old_pts),
    nrow(old_dated),
    nrow(old_undated),
    nrow(new_pts),
    sum(dup_old),
    sum(final$Origin == "new"),
    nrow(final)
  ),
  stringsAsFactors = FALSE
)

xlsx_path <- np(out_dir, "месяцы_фототочек.xlsx")
wb <- createWorkbook()
addWorksheet(wb, "Месяцы")
addWorksheet(wb, "Папки")
addWorksheet(wb, "Итог")
writeData(wb, "Месяцы", months)
writeData(wb, "Папки", folders_sheet)
writeData(wb, "Итог", summary_sheet)
header <- createStyle(textDecoration = "bold", fgFill = "#1B4F72", fontColour = "#FFFFFF",
                      halign = "center", valign = "center", textRotation = 0, wrapText = TRUE)
for (sh in c("Месяцы", "Папки", "Итог")) {
  addStyle(wb, sh, header, rows = 1, cols = 1:20, gridExpand = TRUE)
  freezePane(wb, sh, firstRow = TRUE)
  setColWidths(wb, sh, cols = 1:12, widths = "auto")
}
addFilter(wb, "Месяцы", rows = 1, cols = 1:ncol(months))
addFilter(wb, "Папки", rows = 1, cols = 1:ncol(folders_sheet))
status_fill <- c(
  "уже было" = "#D6EAF8",
  "добавлено сейчас" = "#D5F5E3",
  "дополнено" = "#FDEBD0",
  "нет точек" = "#F4F6F7"
)
status_col <- which(names(months) == "Статус")
for (st in names(status_fill)) {
  idx <- which(months$Статус == st) + 1
  if (!length(idx)) next
  sty <- createStyle(fgFill = status_fill[[st]])
  addStyle(wb, "Месяцы", sty, rows = idx, cols = status_col, stack = TRUE)
}
saveWorkbook(wb, xlsx_path, overwrite = TRUE)
say("xlsx saved")

# log line per month for the console
for (i in seq_len(nrow(months))) {
  code <- switch(months$Статус[i],
    "уже было" = "old",
    "добавлено сейчас" = "NEW",
    "дополнено" = "both",
    "none"
  )
  cat(sprintf("%-10s old=%5d new=%5d tot=%5d %s\n",
              months$Год_месяц[i], months$Точек_уже_было[i], months$Точек_добавлено[i],
              months$Точек_всего[i], code))
}

# ---- map ----
say("Building map, points", nrow(final))
fmt_when <- function(dt) {
  p <- as.POSIXct(dt, format = "%Y:%m:%d %H:%M:%S", tz = "UTC")
  out <- format(p, "%Y-%m-%d %H:%M")
  out[is.na(p)] <- "дата не записана"
  out
}
nz <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}
esc <- function(x) as.character(htmlEscape(nz(x)))
file_line <- ifelse(nz(final$FileName) == "", "", paste0("Файл: ", esc(final$FileName), "<br>"))
idx_line <- ifelse(is.na(final$PhotoIndex), "", paste0("Номер в папке: ", final$PhotoIndex, "<br>"))
origin_txt <- ifelse(final$Origin == "new", "добавлена сейчас", "уже была в points")
final$popup <- paste0(
  "<div style='font-family:Segoe UI,sans-serif;font-size:13px;line-height:1.4'>",
  "<b>", esc(fmt_when(final$DateTaken)), "</b><br>",
  "Папка: ", esc(final$SourceFolder), "<br>",
  file_line, idx_line,
  "Широта: ", sprintf("%.5f", final$Latitude), "<br>",
  "Долгота: ", sprintf("%.5f", final$Longitude), "<br>",
  "Откуда: ", origin_txt,
  "</div>"
)

num_years <- sort(unique(final$Year[final$Year != "без даты"]))
year_levels <- c(num_years, if (any(final$Year == "без даты")) "без даты")
pal_cols <- viridisLite::viridis(length(num_years))
if (any(year_levels == "без даты")) pal_cols <- c(pal_cols, "#8E8E8E")
names(pal_cols) <- year_levels

m <- leaflet(
  options = leafletOptions(minZoom = 2),
  width = "100%", height = "100%"
) %>%
  addProviderTiles(providers$OpenStreetMap, group = "Карта") %>%
  addProviderTiles(providers$Esri.WorldImagery, group = "Спутник") %>%
  addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE))

for (yr in year_levels) {
  sub <- final[final$Year == yr, , drop = FALSE]
  m <- addCircleMarkers(
    m,
    lng = sub$Longitude,
    lat = sub$Latitude,
    radius = 6,
    stroke = TRUE,
    weight = 1,
    color = "#ffffff",
    opacity = 0.95,
    fillColor = unname(pal_cols[[yr]]),
    fillOpacity = 0.9,
    popup = sub$popup,
    group = yr,
    clusterOptions = markerClusterOptions(
      showCoverageOnHover = FALSE,
      spiderfyOnMaxZoom = TRUE,
      disableClusteringAtZoom = 17,
      maxClusterRadius = 45
    )
  )
}

m <- m %>%
  addLayersControl(
    baseGroups = c("Карта", "Спутник"),
    overlayGroups = year_levels,
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  addLegend(
    position = "bottomright",
    colors = unname(pal_cols[year_levels]),
    labels = year_levels,
    title = "Год съёмки",
    opacity = 1
  ) %>%
  addControl(
    html = paste0(
      "<div style='background:#fff;padding:8px 12px;border-radius:8px;",
      "box-shadow:0 1px 4px rgba(0,0,0,.25);font-family:Segoe UI,sans-serif;font-size:13px;max-width:260px'>",
      "<b>Точки по фотографиям</b><br>",
      "На карте ", format(nrow(final), big.mark = " "), " точек.<br>",
      "Кластер распадается при приближении.<br>",
      "Клик по точке показывает дату, папку и координаты.",
      "</div>"
    ),
    position = "topright"
  ) %>%
  fitBounds(
    lng1 = min(final$Longitude), lat1 = min(final$Latitude),
    lng2 = max(final$Longitude), lat2 = max(final$Latitude)
  )

html_path <- np(out_dir, "фототочки.html")
say("Writing html")
self_ok <- isTRUE(rmarkdown::pandoc_available())
wrote <- tryCatch({
  saveWidget(m, html_path, selfcontained = self_ok, title = "Фототочки")
  TRUE
}, error = function(e) {
  say("selfcontained failed, writing with library folder:", conditionMessage(e))
  saveWidget(m, html_path, selfcontained = FALSE, title = "Фототочки")
  FALSE
})
html <- readLines(html_path, warn = FALSE, encoding = "UTF-8")
html <- sub(
  "<head>",
  paste0(
    "<head><style>html,body{height:100%;margin:0;padding:0}",
    "#htmlwidget_container,.html-widget,.leaflet{height:100vh !important;width:100vw !important}</style>"
  ),
  html
)
con <- file(html_path, open = "wt", encoding = "UTF-8")
writeLines(html, con)
close(con)
say("MAP saved selfcontained", isTRUE(wrote) && self_ok)
say("ALL DONE final", nrow(final))

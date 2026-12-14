# GLC 4 declares time at the variable level. Keep the primary timestamp
# independent of the order and subset of columns requested by the caller.
glc_temporal_types <- function() c("date", "datetime", "time")

glc_temporal_error <- function(name, reason) {
  glc_abort(
    "Invalid temporal metadata for {.val {name}}. {reason}",
    class = "glcdp_datetime_metadata"
  )
}

glc_temporal_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

glc_temporal_format <- function(format, type, name) {
  if (!glc_temporal_string(format)) {
    glc_temporal_error(name, "A format is required.")
  }
  tokens <- c(
    YYYY = "%Y",
    MM = "%m",
    DD = "%d",
    HH = "%H",
    hh = "%H",
    mm = "%M",
    ss = "%S"
  )
  for (token in names(tokens)) {
    format <- gsub(token, tokens[[token]], format, fixed = TRUE)
  }
  directives <- regmatches(format, gregexpr("%.", format))[[1L]]
  has <- function(x) any(directives %in% paste0("%", strsplit(x, "")[[1L]]))
  if (
    has("Z") ||
      grepl(
        "%",
        gsub("%[aAwdbBmyYHIpMSfzjUWcxXGuV%]", "", format),
        fixed = TRUE
      )
  ) {
    glc_temporal_error(
      name,
      "Unsupported format directive. Use %z for numeric offsets."
    )
  }
  calendar <- has("Yy") && (has("j") || (has("mbB") && has("d")))
  clock <- has("HI") && has("M")
  if (
    (type != "time" && !calendar) ||
      (type != "date" && !clock) ||
      (type == "date" && has("HIMSpfXcz")) ||
      (type == "time" && has("YymdjbBaAwUWGVuxc"))
  ) {
    glc_temporal_error(
      name,
      paste("Incomplete or incompatible", type, "format.")
    )
  }
  format
}

glc_temporal_spec <- function(fields, type, name) {
  has <- function(key) key %in% names(fields)
  if (!type %in% glc_temporal_types()) {
    if (
      any(
        c("format", "timezone", "time_standalone", "date_column") %in%
          names(fields)
      )
    ) {
      glc_temporal_error(
        name,
        "Temporal fields require a date, time or datetime."
      )
    }
    return(NULL)
  }
  if (has("units") || has("factor_levels")) {
    glc_temporal_error(
      name,
      "Temporal columns cannot declare units or factor levels."
    )
  }
  glc_temporal_format(fields$format, type, name)
  standalone <- fields$time_standalone
  if (type == "time") {
    if (
      !is.logical(standalone) || length(standalone) != 1L || is.na(standalone)
    ) {
      glc_temporal_error(name, "A time must declare a boolean time_standalone.")
    }
    if (!standalone && !glc_temporal_string(fields$date_column)) {
      glc_temporal_error(name, "A paired time must declare its date column.")
    }
  } else if (has("time_standalone")) {
    glc_temporal_error(name, "Only a time can declare time_standalone.")
  }
  if (has("date_column") && !identical(standalone, FALSE)) {
    glc_temporal_error(name, "Only a paired time can reference a date column.")
  }
  if (type == "date" && has("timezone")) {
    glc_temporal_error(name, "A date cannot declare a time zone.")
  }
  zone <- fields$timezone
  if (type == "datetime" || identical(standalone, FALSE) || has("timezone")) {
    if (!glc_temporal_string(zone) || !zone %in% OlsonNames()) {
      glc_abort(
        "Variable {.val {name}} requires a valid IANA time zone.",
        class = "glcdp_timezone_error"
      )
    }
  }
  list(
    format = fields$format,
    timezone = zone %||% NA_character_,
    time_standalone = standalone %||% NA,
    date_column = fields$date_column %||% NA_character_
  )
}

glc_temporal_anchor <- function(raw, variables, id) {
  names(raw) <- sub("^dataset_file_datetime_", "", names(raw))
  names(variables) <- vapply(variables, function(v) v$name, character(1))
  if (anyDuplicated(names(variables))) {
    glc_temporal_error(id, "Variable names must be unique.")
  }
  for (v in variables) {
    ref <- v$temporal$date_column
    if (
      identical(v$temporal$time_standalone, FALSE) &&
        !identical(variables[[ref]]$type, "date")
    ) {
      glc_temporal_error(
        v$name,
        "The referenced date must be a date column in the same file group."
      )
    }
  }
  if (!glc_temporal_string(raw$date) || !glc_temporal_string(raw$source)) {
    glc_temporal_error(id, "The main date and source are required.")
  }
  spec <- list(
    source = raw$source,
    date = raw$date,
    date_format = NA_character_,
    time = NA_character_,
    time_format = NA_character_
  )
  if (raw$source == "collection") {
    if (
      !glc_temporal_string(raw$type) ||
        !raw$type %in% c("date", "datetime") ||
        any(c("time", "timeformat") %in% names(raw))
    ) {
      glc_temporal_error(id, "A collection requires a fixed date or datetime.")
    }
    fields <- raw[intersect(names(raw), "timezone")]
    fields$format <- raw$dateformat
    temporal <- glc_temporal_spec(fields, raw$type, id)
    spec$date_format <- temporal$format
    spec$type <- raw$type
    # Check constants even for metadata-only inspection and empty selections.
    glc_parse_temporal(
      raw$date,
      list(name = id, type = raw$type, temporal = temporal),
      "error"
    )
  } else if (raw$source == "column") {
    if (
      any(c("type", "timezone", "dateformat", "timeformat") %in% names(raw))
    ) {
      glc_temporal_error(
        id,
        "Column formats and time zones belong on the variables."
      )
    }
    anchor <- variables[[raw$date]]
    if (is.null(anchor) || !anchor$type %in% c("date", "datetime")) {
      glc_temporal_error(
        id,
        "The main reference must identify a date or datetime column."
      )
    }
    spec$date_format <- anchor$temporal$format
    spec$type <- anchor$type
    temporal <- anchor$temporal
    if ("time" %in% names(raw)) {
      time <- if (glc_temporal_string(raw$time)) variables[[raw$time]]
      if (!identical(time$temporal$date_column, raw$date)) {
        glc_temporal_error(
          id,
          "The main time must be paired with the main date."
        )
      }
      temporal <- time$temporal
      spec$time <- time$name
      spec$time_format <- temporal$format
      spec$type <- "datetime"
    }
  } else {
    glc_temporal_error(id, "Unknown main datetime source.")
  }
  list(datetime = spec, timezone = temporal$timezone)
}

glc_temporal_columns <- function(variables) {
  field <- function(key, default = NA_character_) {
    vapply(variables, function(v) v$temporal[[key]] %||% default, default)
  }
  tibble::tibble(
    format = field("format"),
    timezone = field("timezone"),
    time_standalone = field("time_standalone", NA),
    date_column = field("date_column")
  )
}

# strptime() accepts 24:00, leap seconds and trailing text. Enforce the
# declared clock bounds before parsing. Extract fractions and numeric offsets
# separately so colon offsets and Z work consistently across platforms.
glc_temporal_pattern <- function(format, capture = NULL) {
  parts <- regmatches(format, gregexpr("%.|[^%]+", format))[[1L]]
  patterns <- c(
    "%Y" = "[0-9]{4}",
    "%y" = "[0-9]{2}",
    "%j" = "[0-9]{1,3}",
    "%m" = "[0-9]{1,2}",
    "%d" = " ?[0-9]{1,2}",
    "%H" = "(?:2[0-3]|[01]?[0-9])",
    "%I" = "(?:1[0-2]|0?[1-9])",
    "%M" = "[0-5]?[0-9]",
    "%S" = "[0-5]?[0-9]",
    "%f" = "[0-9]{1,6}",
    "%z" = "(?:Z|[+-](?:2[0-3]|[01][0-9]):?[0-5][0-9])",
    "%%" = "%"
  )
  pattern <- vapply(
    parts,
    function(part) {
      value <- if (part %in% names(patterns)) {
        patterns[[part]]
      } else if (startsWith(part, "%")) {
        ".+?"
      } else {
        paste0("\\Q", part, "\\E")
      }
      if (identical(part, capture)) paste0(")(", value, ")(") else value
    },
    character(1)
  )
  paste0("^(", paste0(pattern, collapse = ""), ")$")
}

glc_parse_temporal <- function(values, variable, mode, dates = NULL) {
  spec <- variable$temporal
  type <- variable$type
  zone <- spec$timezone
  format <- glc_temporal_format(spec$format, type, variable$name)
  raw <- trimws(values)
  raw[!nzchar(raw)] <- NA_character_
  wall <- raw
  offset <- NULL
  fraction <- 0
  if (type != "date") {
    wall[
      !grepl(glc_temporal_pattern(format), wall, perl = TRUE)
    ] <- NA_character_
  }
  if (grepl("%z", format, fixed = TRUE)) {
    pattern <- glc_temporal_pattern(format, "%z")
    token <- sub(pattern, "\\2", wall, perl = TRUE)
    token <- sub(":", "", sub("Z", "+0000", token))
    offset <- as.numeric(substr(token, 2, 3)) *
      3600 +
      as.numeric(substr(token, 4, 5)) * 60
    negative <- which(startsWith(token, "-"))
    offset[negative] <- -offset[negative]
    wall <- sub(pattern, "\\1\\3", wall, perl = TRUE)
    format <- sub("%z", "", format, fixed = TRUE)
  }
  if (grepl("%f", format, fixed = TRUE)) {
    pattern <- glc_temporal_pattern(format, "%f")
    fraction <- as.numeric(sub(pattern, "0.\\2", wall, perl = TRUE))
    wall <- sub(pattern, "\\1\\3", wall, perl = TRUE)
    format <- sub("%f", "", format, fixed = TRUE)
  }
  # Use a fixed origin for seconds since midnight, never the machine's date.
  if (type == "time") {
    wall <- paste("1970-01-01", wall)
    format <- paste("%Y-%m-%d", format)
  }
  parsed <- suppressWarnings(strptime(
    paste0(wall, "!"),
    paste0(format, "!"),
    tz = "UTC"
  ))
  seconds <- as.numeric(parsed) + fraction
  invalid <- !is.na(raw) & is.na(seconds)
  if (type == "date") {
    result <- as.Date(parsed)
  } else if (isTRUE(spec$time_standalone)) {
    # A clock with an explicit offset cannot be represented losslessly as hms.
    result <- if (is.null(offset)) hms::hms(seconds) else raw
  } else {
    if (type == "time") seconds <- as.numeric(dates) * 86400 + seconds
    if (is.null(offset)) {
      result <- lubridate::force_tz(
        lubridate::as_datetime(seconds),
        zone,
        roll_dst = c("NA", "pre")
      )
      invalid <- invalid | (!is.na(seconds) & is.na(result))
    } else {
      result <- lubridate::as_datetime(seconds - offset, tz = zone)
      # Compare at the actual instant, including either side of a repeated hour.
      local <- lubridate::force_tz(result, "UTC")
      invalid <- invalid |
        (!is.na(seconds) &
          (is.na(local) | abs(as.numeric(local) - seconds) > 1e-6))
    }
  }
  if (any(invalid)) {
    glc_problem(
      paste0(
        "Could not parse ",
        sum(invalid),
        " value(s) in temporal column `",
        variable$name,
        "`. Check the format, calendar date, time zone and UTC offset."
      ),
      mode,
      class = "glcdp_datetime_parse"
    )
    result[invalid] <- NA
  }
  result
}

glc_read_temporal <- function(data, group, mode) {
  # Parse dates first, even if the date follows a paired time in the file.
  for (type in glc_temporal_types()) {
    for (variable in group$variables) {
      if (variable$type != type) next
      ref <- variable$temporal$date_column
      dates <- if (!is.na(ref)) data[[ref]]
      data[[variable$name]] <- glc_parse_temporal(
        data[[variable$name]],
        variable,
        mode,
        dates
      )
    }
  }
  spec <- group$datetime
  if (spec$source == "collection") {
    variable <- list(
      name = group$id,
      type = spec$type,
      temporal = list(format = spec$date_format, timezone = group$timezone)
    )
    main <- rep(glc_parse_temporal(spec$date, variable, mode), nrow(data))
  } else {
    main <- data[[if (is.na(spec$time)) spec$date else spec$time]]
  }
  list(data = data, datetime = main)
}

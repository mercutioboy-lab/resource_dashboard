# Loader functions for the utilisation dashboard. In app.R, add this line just
# above `ui <- ...`:  source("load_functions.R", local = TRUE)

clean_names <- function(x) gsub("[^a-z0-9]+", "_", tolower(trimws(x)))

month_label <- function(x) {
  s <- tolower(trimws(as.character(x)))
  i <- match(s, tolower(month.abb))
  if (is.na(i)) i <- match(s, tolower(month.name))
  if (is.na(i)) NA_character_ else month.abb[i]
}

normalise_data <- function(raw) {
  x <- as.data.frame(raw, check.names = FALSE, stringsAsFactors = FALSE)
  names(x) <- trimws(names(x))
  n <- clean_names(names(x))
  pick <- function(aliases) {
    i <- match(aliases, n)
    i <- i[!is.na(i)]
    if (length(i)) i[1] else NA_integer_
  }
  ip <- pick(c("programmer", "team_member", "team_member_name"))
  im <- pick("manager")
  ij <- pick(c("project", "study", "study_number", "name"))
  il <- pick(c("lead_programmer", "lead", "spl"))
  is_col <- pick(c("study_number", "study"))
  if (is.na(ip) || is.na(im))
    stop("Required columns are Programmer/Team member and Manager. Found: ",
         paste(names(x), collapse = ", "))
  
  text <- function(i, default = "Unspecified") {
    if (is.na(i)) return(rep(default, nrow(x)))
    v <- trimws(as.character(x[[i]]))
    v[is.na(v) | v == ""] <- default
    v
  }
  base <- data.frame(Programmer = text(ip), Manager = text(im), Project = text(ij),
                     Lead_Programmer = text(il), Study_Number = text(is_col),
                     stringsAsFactors = FALSE)
  
  ih <- pick(c("hours_utilised", "hours_utilized", "hours"))
  it <- pick("month")
  if (!is.na(ih) && !is.na(it)) {                      # long layout
    out <- cbind(base, Month = text(it), Hours_Utilised = x[[ih]])
  } else {                                             # wide layout (JAN, FEB, ...)
    month_cols <- which(!is.na(vapply(names(x), month_label, character(1))))
    if (!length(month_cols)) stop("No month columns found.")
    wide <- x[month_cols]
    names(wide) <- vapply(names(x)[month_cols], month_label, character(1))
    out <- tidyr::pivot_longer(cbind(base, wide), cols = dplyr::all_of(names(wide)),
                               names_to = "Month", values_to = "Hours_Utilised")
  }
  # Keep months in the workbook's order, not alphabetical
  out$Month <- factor(out$Month, levels = unique(as.character(out$Month)))
  out$Hours_Utilised <- suppressWarnings(as.numeric(as.character(out$Hours_Utilised)))
  out$Hours_Utilised[is.na(out$Hours_Utilised)] <- 0
  
  out %>%
    dplyr::group_by(Manager, Project, Lead_Programmer, Programmer, Study_Number, Month) %>%
    dplyr::summarise(Hours_Utilised = sum(Hours_Utilised), .groups = "drop")
}

read_workbook <- function(path, ext) {
  if (ext == "csv")
    return(readr::read_csv(path, show_col_types = FALSE, name_repair = "minimal"))
  # Your data is on the first sheet with a single header row
  readxl::read_excel(path, sheet = 1)
}
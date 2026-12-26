# A curve needs one row per individual. survfit() does not notice repeated
# measurements, so the estimate would silently be wrong.
check_id <- function(data) {
  if (is.null(data$id)) return(data)
  data <- ungroup_id(data)
  key <- data[c("PANEL", "group", "id")]
  repeated <- unique(data$id[duplicated(key) & !is.na(data$id)])
  if (length(repeated) > 0) {
    shown <- paste(utils::head(repeated, 5), collapse = ", ")
    if (length(repeated) > 5) shown <- paste0(shown, ", ...")
    stop("Survival curves need one row per individual, but ", length(repeated),
      " `id` value(s) occur more than once in the same curve: ", shown, ".\n",
      "Data in long format (one row per visit) must be summarised first, see ",
      "`?geom_surv`.", call. = FALSE)
  }
  data
}

# ggplot2 groups by all discrete variables. With a discrete id, every individual
# would become a separate curve, so group again without it.
ungroup_id <- function(data) {
  discrete <- names(data)[vapply(data, function(x) {
    is.factor(x) || is.character(x) || is.logical(x)
  }, logical(1))]
  if (!"id" %in% discrete) return(data)
  discrete <- setdiff(discrete, c("PANEL", "label", "group"))
  code <- function(columns) {
    if (length(columns) == 0) return(rep(-1L, nrow(data)))
    as.integer(interaction(data[columns], drop = TRUE, lex.order = TRUE))
  }
  # Leave a group that the user has set
  automatic <- code(discrete)
  pairs <- unique(data.frame(automatic, group = data$group))
  if (!anyDuplicated(pairs$automatic) && !anyDuplicated(pairs$group)) {
    data$group <- code(setdiff(discrete, "id"))
  }
  data
}

shown <- new.env(parent = emptyenv())

inform_km <- function() {
  if (isTRUE(shown$km) || isTRUE(getOption("ggsurvcurv.quiet"))) return(invisible())
  shown$km <- TRUE
  message(
    "Kaplan-Meier curves assume that:\n",
    "* The time of each event is known. If events are only known to lie between ",
    "two time points, such as two visits, use `geom_icens()`.\n",
    "* The data have one row per individual. Map `id` to check this, for example ",
    "`aes(id = patient)`.\n",
    "This message is shown once per session. To turn it off, use ",
    "`options(ggsurvcurv.quiet = TRUE)`."
  )
}

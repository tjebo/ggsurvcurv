shown <- new.env(parent = emptyenv())

# Shows each message once per session
inform_once <- function(name, text) {
  if (isTRUE(shown[[name]]) || isTRUE(getOption("ggsurvcurv.quiet"))) {
    return(invisible())
  }
  shown[[name]] <- TRUE
  message(text)
}

inform_assumptions <- function(km) {
  inform_once("rows", "Did you include only one row per individual? See ?geom_surv")
  if (km) {
    inform_once("km", paste(
      "Kaplan-Meier needs exact event times.",
      "For events between two time points,",
      "use method = \"turnbull\" or geom_icens()"
    ))
  }
}

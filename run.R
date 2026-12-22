# Run from the project root. Default to the two existing local RDS inputs.
run_abs <- function(mode = "offline") {
  stages <- sort(list.files("R", pattern="^[0-9]{2}_.*[.]R$", full.names=TRUE))
  stopifnot(length(stages)==8L)
  steps <- switch(mode, offline=6:8, full=1:8, lookup=5:8, figures=7:8,
                  stop("Choose offline, full, lookup or figures"))
  for (i in steps) {
    message("Running ",stages[i])
    sys.source(stages[i], envir=new.env(parent=globalenv()))
  }
  dir.create("data/validation",recursive=TRUE,showWarnings=FALSE)
  writeLines(capture.output(sessionInfo()),"data/validation/session.txt")
}

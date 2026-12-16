## Rebuild the two web pages with the current engine.R built in:
##   index.html      the CPET report
##   interpret.html  the same report plus the Interpretation tab
## Needed only for copies opened from a folder on your computer; on GitHub
## Pages both pages read engine.R directly. Run from this folder.
tpl <- readLines("index_template.html", warn = FALSE, encoding = "UTF-8")
eng <- readLines("engine.R", warn = FALSE, encoding = "UTF-8")
stopifnot(!any(grepl("</script", eng, ignore.case = TRUE)))
build <- function(out, title, interpret, note, tag) {
  t <- gsub("@@APPTITLE@@", title, tpl, fixed = TRUE)
  t <- gsub("@@APPTAG@@", tag, t, fixed = TRUE)
  t <- gsub("@@INTERPRET@@", interpret, t, fixed = TRUE)
  t <- gsub("@@APPNOTE@@", note, t, fixed = TRUE)
  i <- grep("@@ENGINE@@", t, fixed = TRUE)
  parts <- strsplit(t[i], "@@ENGINE@@", fixed = TRUE)[[1]]   # text before and after the marker
  e <- eng; e[1] <- paste0(parts[1], e[1]); e[length(e)] <- paste0(e[length(e)], parts[2])
  writeLines(c(t[seq_len(i - 1)], e, t[-seq_len(i)]), out, useBytes = TRUE)
  message(out, " rebuilt with the current engine.R")
}
build("index.html", "CPET Workbench", "FALSE", "", "Cardiopulmonary Exercise Test Analysis")
build("interpret.html", "CPET Assessment Workbench", "TRUE",
      " The report adds an Interpretation tab with areas to improve, a starting prescription, a 12-week program and readings, and a Weekly plan tab.",
      "Customized Exercise Interpretation and Prescription")

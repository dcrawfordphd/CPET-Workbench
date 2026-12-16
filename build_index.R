## Rebuild the web pages with the current engine.R built in:
##   index.html      the CPET report
##   interpret.html  the same report plus the Interpretation tab
##   week2-5.html    staged versions of the CPET report for Unit 1
## Needed only for copies opened from a folder on your computer; on GitHub
## Pages both pages read engine.R directly. Run from this folder.
tpl <- readLines("index_template.html", warn = FALSE, encoding = "UTF-8")
eng <- readLines("engine.R", warn = FALSE, encoding = "UTF-8")
stopifnot(!any(grepl("</script", eng, ignore.case = TRUE)))
build <- function(out, title, interpret, note, tag, tabs = "NULL", stage = "NULL") {
  t <- gsub("@@APPTITLE@@", title, tpl, fixed = TRUE)
  t <- gsub("@@APPTAG@@", tag, t, fixed = TRUE)
  t <- gsub("@@INTERPRET@@", interpret, t, fixed = TRUE)
  t <- gsub("@@TABS@@", tabs, t, fixed = TRUE)
  t <- gsub("@@STAGE@@", stage, t, fixed = TRUE)
  t <- gsub("@@APPNOTE@@", note, t, fixed = TRUE)
  i <- grep("@@ENGINE@@", t, fixed = TRUE)
  parts <- strsplit(t[i], "@@ENGINE@@", fixed = TRUE)[[1]]   # text before and after the marker
  e <- eng; e[1] <- paste0(parts[1], e[1]); e[length(e)] <- paste0(e[length(e)], parts[2])
  writeLines(c(t[seq_len(i - 1)], e, t[-seq_len(i)]), out, useBytes = TRUE)
  message(out, " rebuilt with the current engine.R")
}
# Staged versions for Unit 1: each week unlocks the tabs that week's worksheet needs
stages <- list(
  list(file = "week2.html", label = "Week 2: Performance lens", tabs = c("fitness", "thresholds", "zones", "data"),
       note = "Fitness, Thresholds and Training zones"),
  list(file = "week3.html", label = "Week 3: Cardiovascular lens", tabs = c("fitness", "thresholds", "zones", "cardio", "data"),
       note = "Fitness, Thresholds, Training zones and Cardiovascular"),
  list(file = "week4.html", label = "Week 4: Ventilatory lens", tabs = c("fitness", "thresholds", "zones", "cardio", "vent", "data"),
       note = "Fitness, Thresholds, Training zones, Cardiovascular and Ventilatory"),
  list(file = "week5.html", label = "Week 5: Metabolic lens", tabs = c("fitness", "thresholds", "zones", "cardio", "vent", "rer", "fat", "data"),
       note = "every analysis tab, including Metabolic and Fat oxidation"))
for (st in stages)
  build(st$file, paste0("CPET Workbench · ", sub(":.*", "", st$label)), "FALSE",
        paste0(" This version shows ", st$note, ". More tabs unlock in later weeks."),
        paste0("Unit 1 · ", sub("^[^:]*: ", "", st$label)),
        tabs = paste0("c(", paste0('"', st$tabs, '"', collapse = ", "), ")"),
        stage = paste0('"', st$label, '"'))
build("index.html", "CPET Workbench", "FALSE", "", "Cardiopulmonary Exercise Test Analysis")
build("interpret.html", "CPET Assessment Workbench", "TRUE",
      " The report adds an Interpretation tab with areas to improve, a starting prescription, a 12-week program and readings, and a Weekly plan tab.",
      "Customized Exercise Interpretation and Prescription")

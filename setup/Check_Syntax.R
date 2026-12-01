# Run from repository root. Parsing is not an execution or scientific validation test.
files <- list.files("scripts", pattern = "[.]R$", full.names = TRUE)
stopifnot(length(files) == 7L)
for (f in files) {
  parse(file = f, encoding = "UTF-8")
  message("Parsed: ", f)
}
message("All seven scripts parsed; no analysis was executed.")

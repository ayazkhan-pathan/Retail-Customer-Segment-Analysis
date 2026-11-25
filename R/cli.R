# A small command-line parser for the scripts, in base R.
#
# `defaults` names the options that take a value (--data-dir becomes
# data_dir); `flags` names the switches. Both --name value and --name=value
# work. Returns the options as a list, with help = TRUE for -h or --help.
parse_cli <- function(args, defaults = list(), flags = character()) {
  opts <- defaults
  for (f in flags) opts[[f]] <- FALSE
  opts$help <- FALSE
  i <- 1
  while (i <= length(args)) {
    arg <- args[i]
    if (arg %in% c("-h", "--help")) {
      opts$help <- TRUE
      i <- i + 1
      next
    }
    if (!startsWith(arg, "--")) stop("Unexpected argument: ", arg, call. = FALSE)
    parts <- strsplit(sub("^--", "", arg), "=", fixed = TRUE)[[1]]
    key <- gsub("-", "_", parts[1], fixed = TRUE)
    if (key %in% flags) {
      if (length(parts) > 1) stop("--", parts[1], " takes no value", call. = FALSE)
      opts[[key]] <- TRUE
      i <- i + 1
    } else if (key %in% names(defaults)) {
      if (length(parts) > 1) {
        opts[[key]] <- paste(parts[-1], collapse = "=")
        i <- i + 1
      } else {
        if (i == length(args)) stop("--", parts[1], " needs a value", call. = FALSE)
        opts[[key]] <- args[i + 1]
        i <- i + 2
      }
    } else {
      stop("Unknown option: --", parts[1], call. = FALSE)
    }
  }
  opts
}

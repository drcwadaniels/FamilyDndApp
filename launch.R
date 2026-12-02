# Launch the Family Adventures GM Companion.
# Prompts for the app folder (containing app.R) and the autosave folder,
# then starts the app in the browser. Run with: source("launch.R")

# Tries each picker in turn; a NULL/empty result falls through to the next,
# since Positron's picker can return NULL without showing a dialog.
pick_dir <- function(caption, default) {
  default <- normalizePath(default, winslash = '/', mustWork = FALSE)
  valid <- function(d) {
    length(d) == 1 && !is.na(d) && nzchar(d)
  }
  # Positron / RStudio folder picker
  if (
    requireNamespace('rstudioapi', quietly = TRUE) &&
      rstudioapi::isAvailable()
  ) {
    d <- tryCatch(
      rstudioapi::selectDirectory(caption, path = default),
      error = function(e) NULL
    )
    if (valid(d)) {
      return(d)
    }
  }
  # Native Windows dialog
  if (.Platform$OS.type == 'windows') {
    d <- tryCatch(
      utils::choose.dir(default, caption),
      error = function(e) NULL
    )
    if (valid(d)) {
      return(d)
    }
  }
  # Console prompt: Enter accepts the default, q cancels
  if (interactive()) {
    a <- trimws(readline(sprintf(
      '%s - press Enter for [%s], type a path, or q to cancel: ',
      caption,
      default
    )))
    a <- gsub('^["\']|["\']$', '', a)
    if (tolower(a) == 'q') {
      return(NULL)
    }
    return(if (nzchar(a)) a else default)
  }
  default
}

app_default <- if (file.exists('src/app.R')) 'src' else getwd()
app_dir <- pick_dir('Folder containing app.R', app_default)
if (is.null(app_dir)) {
  stop('No app folder chosen - launch cancelled.', call. = FALSE)
}
if (!file.exists(file.path(app_dir, 'app.R'))) {
  stop('No app.R found in ', app_dir, call. = FALSE)
}

save_default <- getOption('familydnd.autosave_dir', file.path(app_dir, 'autosaves'))
save_dir <- pick_dir('Autosave folder', save_default)
if (is.null(save_dir)) {
  stop('No autosave folder chosen - launch cancelled.', call. = FALSE)
}
dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)

options(familydnd.autosave_dir = save_dir)
message('App folder:      ', normalizePath(app_dir, winslash = '/'))
message('Autosave folder: ', normalizePath(save_dir, winslash = '/'))
shiny::runApp(app_dir, launch.browser = TRUE)

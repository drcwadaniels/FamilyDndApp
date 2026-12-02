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

# Last-used folders live in the per-user R config dir, outside the repo.
prefs_file <- file.path(tools::R_user_dir('FamilyDndApp', 'config'), 'last-folders.rds')
last <- if (file.exists(prefs_file)) {
  tryCatch(as.list(readRDS(prefs_file)), error = function(e) list())
} else {
  list()
}

app_default <- if (!is.null(last$app_dir) && file.exists(file.path(last$app_dir, 'app.R'))) {
  last$app_dir
} else if (file.exists('src/app.R')) {
  'src'
} else {
  getwd()
}
app_dir <- pick_dir('Folder containing app.R', app_default)
if (is.null(app_dir)) {
  stop('No app folder chosen - launch cancelled.', call. = FALSE)
}
if (!file.exists(file.path(app_dir, 'app.R'))) {
  stop('No app.R found in ', app_dir, call. = FALSE)
}

save_default <- if (!is.null(last$save_dir) && dir.exists(last$save_dir)) {
  last$save_dir
} else {
  getOption('familydnd.autosave_dir', file.path(app_dir, 'autosaves'))
}
save_dir <- pick_dir('Autosave folder', save_default)
if (is.null(save_dir)) {
  stop('No autosave folder chosen - launch cancelled.', call. = FALSE)
}
dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)

app_dir <- normalizePath(app_dir, winslash = '/')
save_dir <- normalizePath(save_dir, winslash = '/')
dir.create(dirname(prefs_file), showWarnings = FALSE, recursive = TRUE)
tryCatch(
  saveRDS(list(app_dir = app_dir, save_dir = save_dir), prefs_file),
  error = function(e) warning('Could not remember folders: ', conditionMessage(e), call. = FALSE)
)

options(familydnd.autosave_dir = save_dir)
message('App folder:      ', app_dir)
message('Autosave folder: ', save_dir)
shiny::runApp(app_dir, launch.browser = TRUE)

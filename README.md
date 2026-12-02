# FamilyDndApp
App for personal use to help run DnD-style TTRPGs

## Running

Requires the `shiny` and `jsonlite` packages:

```r
install.packages(c("shiny", "jsonlite"))
shiny::runApp("src")
```

Use **Resume last autosave** to pick up where you left off.

### Autosave folder

By default, autosaves go to `autosaves/` inside the app folder (git-ignored). To save elsewhere, set either of these before launching (the option wins if both are set):

```r
options(familydnd.autosave_dir = "~/Dropbox/DnD Campaigns")
# or: Sys.setenv(FAMILYDND_AUTOSAVE_DIR = "~/Dropbox/DnD Campaigns")
shiny::runApp("src")
```

To pick both folders interactively, run `source("launch.R")` from the repo root.

The sidebar shows which autosave folder is in use.

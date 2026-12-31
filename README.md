# FamilyDndApp
App for personal use to help run DnD-style TTRPGs

## Running

Requires the `shiny` and `jsonlite` packages:

```r
install.packages(c("shiny", "jsonlite"))
shiny::runApp("src")
```

Use **Resume last autosave** to pick up where you left off.

### Two ways to play

The **Session Wizard** tab is the guided stream; the **Adventure**, **Characters**, **Encounters** and **Journal** tabs are the unguided one for experienced GMs. Both write to the same campaign state, so you can mix them mid-session.

### Session Wizard

A session is a chain of **scenes**. Opening or loading a campaign starts the wizard at *Open the session*: add each player character right there (no need to visit the Characters tab), then *Set the scene* — choose what kind of scene it is (exposition, decision, fight or free play), give it a name and write the opening narration. *Start this scene* journals it and moves you to *Play the scene*, where the roll controls, per-character −1 / +1 HP buttons, turn order and the scene journal all live on one screen.

The table decides when a scene ends: **End the scene** offers *Another scene* or *End the session*. Ending the session archives your GM notes, clears the board and returns the wizard to *Open the session*.

### Autosave folder

By default, autosaves go to `autosaves/` inside the app folder (git-ignored). To save elsewhere, set either of these before launching (the option wins if both are set):

```r
options(familydnd.autosave_dir = "~/Dropbox/DnD Campaigns")
# or: Sys.setenv(FAMILYDND_AUTOSAVE_DIR = "~/Dropbox/DnD Campaigns")
shiny::runApp("src")
```

To pick both folders interactively, run `source("launch.R")` from the repo root.

The sidebar shows which autosave folder is in use.

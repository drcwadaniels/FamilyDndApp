library(shiny)

# RULE ENGINES -----------------------------------------------------------
dice <- function(n = 1, sides = 20)
  sample.int(sides, n, replace = TRUE)
d20 <- function(mode, low = FALSE, rolls = NULL) {
  x <- if (is.null(rolls))
    dice(if (mode == 'Normal')
      1
      else
        2)
  else
    rolls
  list(dice = x,
       value = if (mode == 'Normal')
         x[1]
       else
         if (xor(mode == 'Advantage', low))
           max(x)
       else
         min(x))
}
result <- function(r, total, target, success, critical = FALSE) {
  list(
    dice = r$dice,
    total = total,
    target = target,
    success = success,
    critical = critical
  )
}
engines <- list(
  'D&D 5e' = list(
    stats = c('STR', 'DEX', 'CON', 'INT', 'WIS', 'CHA'),
    kind = 'd20',
    maxstat = 30,
    defaultstat = 10,
    health = 'Hit Points',
    defense = 'Armor Class',
    low = FALSE,
    actions = c('Check', 'Save', 'Attack'),
    resources = character(),
    test = function(score, target, bonus, mode, action, rolls = NULL) {
      r <- d20(mode, rolls = rolls)
      total <- r$value + floor((score - 10) / 2) + bonus
      attack <- action == 'Attack'
      result(r,
             total,
             target,
             if (attack && r$value == 1)
               FALSE
             else
               if (attack &&
                   r$value == 20)
                 TRUE
             else
               total >= target,
             attack && r$value == 20)
    }
  ),
  'Perils & Princesses' = list(
    stats = c('Resolve', 'Grace', 'Wits'),
    kind = 'princess',
    maxstat = 20,
    defaultstat = 10,
    health = 'Heart Points',
    defense = 'Armor reduction',
    low = TRUE,
    actions = c('Virtue test', 'Melee attack', 'Ranged attack', 'Defend'),
    resources = c('Gift', 'Heart'),
    test = function(score, target, bonus, mode, action, rolls = NULL) {
      r <- d20(mode, TRUE, rolls)
      total <- r$value + bonus
      result(
        r,
        total,
        score,
        total <= score,
        (action %in% c('Melee attack', 'Ranged attack') &&
           r$value == 1) ||
          (action == 'Defend' &&
             r$value == 20)
      )
    }
  ),
  'Dungeons & Kittens' = list(
    kind = 'pool',
    maxstat = 5,
    defaultstat = 3,
    stats = c('Strong', 'Smart', 'Cute'),
    health = 'Heart Points',
    defense = 'Defense (notes only)',
    low = FALSE,
    actions = c('Ability test', 'Meowgic', 'Catfight', 'Open / opposed roll'),
    resources = 'Furr-endship',
    test = function(score, target, bonus, mode, action, rolls =
                      NULL) {
      x <- if (is.null(rolls))
        dice(switch(
          mode,
          Normal = 3L,
          Advantage = 4L,
          Disadvantage = 2L
        ), 6)
      else
        rolls
      kitten_result(x, score, target, 0L)
    }
  )
)
kitten_result <- function(x, score, target, extra = 0L) {
  total <- min(4L, sum(x <= score) + extra)
  r <- result(list(dice = x), total, target, total >= target, any(table(x) >=
                                                                    3L))
  r$score <- score
  r$extra <- extra
  r
}
new_game <- function(system, name)
  list(
    system = system,
    name = name,
    party = list(),
    log = character(),
    scene = '',
    notes = '',
    round = 1L,
    order = character(),
    turn = 1L,
    scenes = list(),
    notes_archive = list()
  )
new_character <- function(name,
                          role,
                          level,
                          hp,
                          armor,
                          stats,
                          gift,
                          heart,
                          notes) {
  list(
    name = name,
    role = role,
    level = level,
    hp = hp,
    maxhp = hp,
    armor = armor,
    stats = stats,
    gift = gift,
    maxgift = gift,
    heart = heart,
    maxheart = heart,
    notes = notes
  )
}

# INTERFACE --------------------------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(
    HTML(
      'body{max-width:1200px;margin:auto;background:#faf9f6} .well{background:#f2efe8} .btn{margin-bottom:5px} pre{white-space:pre-wrap}'
    )
  )),
  titlePanel('Family Adventures — GM Companion v8 (fresh startup)'),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      textInput('campaign', 'New campaign name', 'New Adventure'),
      radioButtons(
        'system',
        'Rule set for new campaign',
        choices = c(
          'D&D 5e' = 'D&D 5e',
          'Perils & Princesses' = 'Perils & Princesses',
          'Dungeons & Kittens' = 'Dungeons & Kittens'
        ),
        selected = 'D&D 5e'
      ),
      helpText(
        'Each launch starts fresh. Create a new campaign or load a saved JSON file. Save your current campaign before replacing it.'
      ),
      actionButton('new', 'New campaign', class =
                     'btn-primary'),
      downloadButton('save', 'Save campaign'),
      fileInput('load', 'Load campaign (.json)', accept =
                  '.json'),
      actionButton('resume', 'Resume last autosave'),
      textOutput('autosave_status'),
      hr(),
      tags$strong(textOutput('campaign_title')),
      textOutput('system_hint'),
      selectInput('actor', 'Active character', NULL),
      verbatimTextOutput('sheet'),
      numericInput(
        'amount',
        'Damage / healing amount',
        1,
        min = 0,
        step = 1
      ),
      actionButton('hurt', 'Damage'),
      actionButton('heal', 'Heal'),
      actionButton('rest', 'Rest / recovery')
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          'Adventure',
          br(),
          textAreaInput('scene', 'Current scene', '', rows = 4, width = '100%'),
          actionButton('archive_scene', 'Archive scene'),
          radioButtons(
            'dice_source',
            'Dice source',
            c(
              'Digital dice' = 'digital',
              'Manual roll (physical dice)' = 'manual'
            ),
            inline = TRUE
          ),
          uiOutput('roll_controls'),
          conditionalPanel(
            "input.dice_source == 'manual'",
            textOutput('test_dice_hint'),
            textInput('manual_test', 'Raw test dice (comma or space separated)')
          ),
          actionButton('roll', 'Roll test', class = 'btn-primary'),
          verbatimTextOutput('outcome'),
          uiOutput('special'),
          hr(),
          fluidRow(
            column(4, numericInput(
              'n', 'Dice', 1, min = 1, max = 100
            )),
            column(4, selectInput(
              'sides', 'Die', c(4, 6, 8, 10, 12, 20, 100), selected = 6
            )),
            column(4, br(), actionButton('free_roll', 'Roll dice'))
          ),
          conditionalPanel(
            "input.dice_source == 'manual'",
            textInput('manual_free', 'Raw free-roll dice (comma or space separated)')
          ),
          verbatimTextOutput('free_result'),
          textInput('event', 'What happened?'),
          actionButton('record', 'Record event')
        ),
        tabPanel(
          'Characters',
          br(),
          textInput('name', 'Name'),
          selectInput('role', 'Role', c('Hero', 'NPC', 'Enemy')),
          numericInput('level', 'Level', 1, min = 1, max = 20),
          uiOutput('character_fields'),
          textAreaInput('bio', 'Class / Gift, inventory, abilities, conditions'),
          actionButton('add', 'Add character'),
          actionButton('edit', 'Edit selected'),
          actionButton('update', 'Save edits'),
          actionButton('remove', 'Remove selected'),
          tableOutput('party')
        ),
        tabPanel(
          'Encounters',
          br(),
          tableOutput('combat'),
          selectizeInput(
            'initiative',
            'Initiative order (pick characters in turn order)',
            choices = NULL,
            multiple = TRUE
          ),
          actionButton('start', 'Start encounter'),
          actionButton('next_turn', 'Next turn'),
          actionButton('end', 'End encounter'),
          textOutput('turn'),
          hr(),
          selectInput('victim', 'Damage target', NULL),
          numericInput('damage', 'Raw damage', 4, min = 0),
          checkboxInput('ignore_armor', 'Ignore armor (critical defense failure, etc.)'),
          actionButton('apply_damage', 'Apply damage')
        ),
        tabPanel(
          'Journal',
          br(),
          textAreaInput(
            'notes',
            'GM notes / quests',
            '',
            rows = 8,
            width = '100%'
          ),
          actionButton('archive_notes', 'Archive notes'),
          h4('Archived notes'),
          verbatimTextOutput('archived_notes'),
          hr(),
          h4('Event journal'),
          verbatimTextOutput('journal'),
          hr(),
          h4('Archived scenes'),
          verbatimTextOutput('scenes')
        )
      )
    )
  )
)

# SERVER -----------------------------------------------------------------
server <- function(input, output, session) {
  # Autosave folder: option > env var > ./autosaves (runApp() sets wd to the app folder).
  autosave_dir <- getOption('familydnd.autosave_dir',
                           Sys.getenv('FAMILYDND_AUTOSAVE_DIR',
                                      file.path(getwd(), 'autosaves')))
  autosave_dir <- normalizePath(path.expand(autosave_dir),
                                winslash = '/',
                                mustWork = FALSE)
  dir.create(autosave_dir,
             showWarnings = FALSE,
             recursive = TRUE)
  archive_notes <- function(g) {
    if (is.null(g$notes_archive))
      g$notes_archive <- list()
    if (length(g$notes) == 1L && nzchar(trimws(g$notes))) {
      g$notes_archive <- c(g$notes_archive, list(list(
        time = format(Sys.time()), text = g$notes
      )))
      g$notes <- ''
    }
    g
  }
  normalize <- function(g) {
    if (is.null(g$scenes))
      g$scenes <- list()
    if (is.null(g$notes_archive))
      g$notes_archive <- list()
    g$log <- as.character(unlist(g$log))
    g$order <- as.character(unlist(g$order))
    g
  }
  # Versioned snapshots avoid replacing a file that Dropbox or Windows has open.
  save_files <- function() {
    paths <- list.files(autosave_dir, pattern = '^snapshot-.*[.]json$', full.names =
                          TRUE)
    if (length(paths))
      paths <- paths[order(file.info(paths)$mtime, basename(paths), decreasing =
                             TRUE)]
    paths
  }
  # Always open a blank campaign; saved files are loaded only by choice.
  default_game <- new_game('D&D 5e', 'New Adventure')
  game <- reactiveVal(default_game)
  campaign_active <- FALSE
  status <- reactiveVal('Ready — create or load a campaign. Autosave begins with play.')
  output$autosave_status <- renderText(paste0(status(), ' (folder: ', autosave_dir, ')'))
  # A non-reactive snapshot also works when the browser disconnects.
  snapshot <- isolate(game())
  persist <- function(g) {
    tryCatch({
      tmp <- tempfile('campaign-', tmpdir = autosave_dir, fileext = '.tmp')
      on.exit(unlink(tmp), add = TRUE)
      jsonlite::write_json(g, tmp, auto_unbox = TRUE, pretty = TRUE)
      # Each completed save has a unique destination; never overwrite latest.json.
      stamp <- gsub('[^0-9]', '', format(Sys.time(), '%Y%m%d%H%M%OS6'))
      dest <- tempfile(paste0('snapshot-', stamp, '-'),
                       tmpdir = autosave_dir,
                       fileext = '.json')
      ok <- FALSE
      for (attempt in seq_len(3L)) {
        ok <- suppressWarnings(file.rename(tmp, dest))
        if (ok)
          break
        Sys.sleep(0.05 * attempt)
      }
      if (!ok)
        stop('Cannot publish new autosave; previous saves preserved')
      # Keep five completed saves; locked older files can be cleaned up later.
      paths <- save_files()
      old <- setdiff(paths, c(dest, head(paths[paths != dest], 4L)))
      if (length(old))
        suppressWarnings(unlink(old))
      TRUE
    }, error = function(e) {
      warning('Autosave failed: ', conditionMessage(e))
      FALSE
    })
  }
  observe(snapshot <<- game())
  # Debounced so typing in scene/notes doesn't write a snapshot per keystroke.
  autosave_game <- debounce(game, 3000)
  observe({
    g <- autosave_game()
    # Never rotate existing backups just because an empty app was opened.
    if (!campaign_active &&
        identical(g, default_game))
      return()
    campaign_active <<- TRUE
    ok <- persist(g)
    status(if (ok)
      paste('Autosaved', format(Sys.time(), '%H:%M:%S'))
      else
        'Autosave failed — download campaign manually')
  }, priority = -100)
  session$onSessionEnded(function() {
    if (!campaign_active && identical(snapshot, default_game))
      return()
    g <- archive_notes(snapshot)
    persist(g)
  })
  last <- reactiveVal(NULL)
  free <- reactiveVal('')
  system_id <- reactiveVal(isolate(game()$system))
  engine <- reactive(engines[[system_id()]])
  princess <- reactive(engine()$kind == 'princess')
  kitten <- reactive(engine()$kind == 'pool')
  actor <- reactive({
    req(input$actor, game()$party[[input$actor]])
    game()$party[[input$actor]]
  })
  log_event <- function(g, text) {
    g$log <- c(g$log, paste(format(Sys.time(), '%H:%M'), text))
    g
  }
  change <- function(id, f, message) {
    g <- game()
    req(id, g$party[[id]])
    g$party[[id]] <- f(g$party[[id]])
    game(log_event(g, message))
  }
  whole <- function(x, lo = 0, hi = 10000, label = 'Value') {
    if (length(x) != 1 || !is.finite(x) || x != floor(x) || x < lo || x > hi) {
      showNotification(sprintf('%s must be a whole number from %s to %s.', label, lo, hi),
                       type = 'error')
      req(FALSE)
    }
    as.integer(x)
  }
  manual <- reactive(identical(input$dice_source, 'manual'))
  test_count <- reactive({
    req(input$mode %in% c('Normal', 'Advantage', 'Disadvantage'))
    if (kitten())
      switch(
        input$mode,
        Normal = 3L,
        Advantage = 4L,
        Disadvantage = 2L
      )
    else if (input$mode == 'Normal')
      1L
    else
      2L
  })
  output$test_dice_hint <- renderText(paste(
    'Roll',
    test_count(),
    paste0('d', if (kitten())
      6
      else
        20),
    'and enter every raw die, not the total.'
  ))
  obtain <- function(n, sides, field) {
    if (!manual())
      return(dice(n, sides))
    raw <- input[[field]]
    x <- if (is.null(raw) ||
             !nzchar(trimws(raw)))
      character()
    else
      strsplit(trimws(raw), '[,[:space:]]+')[[1]]
    values <- suppressWarnings(as.numeric(x))
    if (length(values) != n ||
        any(!is.finite(values)) ||
        any(values != floor(values) | values < 1 | values > sides)) {
      showNotification(sprintf(
        'Enter exactly %d whole die value(s) between 1 and %d.',
        n,
        sides
      ),
      type = 'error')
      req(FALSE)
    }
    updateTextInput(session, field, value = '')
    as.integer(values)
  }
  source_label <- function()
    if (manual())
      '[physical dice]'
  else
    '[digital dice]'
  sync <- function(g) {
    campaign_active <<- TRUE
    g <- normalize(g)
    system_id(g$system)
    game(g)
    last(NULL)
    free('')
    updateRadioButtons(session, 'system', selected = g$system)
    updateTextInput(session, 'campaign', value = g$name)
    updateTextAreaInput(session, 'scene', value = g$scene)
    updateTextAreaInput(session, 'notes', value = g$notes)
  }
  pending <- reactiveVal(NULL)
  observeEvent(input$new, {
    req(input$system %in% names(engines), nzchar(trimws(input$campaign)))
    pending(new_game(input$system, trimws(input$campaign)))
    showModal(modalDialog(
      paste(
        'Create a new',
        input$system,
        'campaign?',
        'Save the current campaign first if needed.'
      ),
      footer = tagList(
        modalButton('Cancel'),
        actionButton('confirm_new', 'Create campaign')
      )
    ))
  })
  observeEvent(input$confirm_new, {
    req(pending())
    removeModal()
    sync(pending())
    pending(NULL)
  })
  output$system_hint <- renderText({
    req(input$system)
    if (input$system != system_id())
      paste('Selected:',
            input$system,
            '— click New campaign to activate.')
    else if (kitten())
      'D&K active: Strong / Smart / Cute; d6 dice pools.'
    else if (princess())
      'P&P active: Resolve / Grace / Wits.'
    else
      'D&D active: six ability scores.'
  })
  observeEvent(input$scene, {
    g <- game()
    g$scene <- input$scene
    game(g)
  }, ignoreInit = TRUE)
  observeEvent(input$notes, {
    g <- game()
    g$notes <- input$notes
    game(g)
  }, ignoreInit = TRUE)
  # reactiveVal only invalidates when the roster actually changes, so HP edits
  # and log entries don't reset selections made elsewhere (e.g. Next turn).
  party_ids <- reactiveVal(character())
  observe(party_ids(as.character(names(game()$party))))
  known_ids <- character()
  observeEvent(party_ids(), {
    ids <- party_ids()
    added <- setdiff(ids, known_ids)
    known_ids <<- ids
    keep <- function(x)
      if (length(x) && x %in% ids)
        x
    else
      head(ids, 1)
    updateSelectInput(session,
                      'actor',
                      choices = ids,
                      selected = if (length(added) == 1L)
                        added
                      else
                        keep(isolate(input$actor)))
    updateSelectInput(session,
                      'victim',
                      choices = ids,
                      selected = keep(isolate(input$victim)))
    updateSelectizeInput(session,
                         'initiative',
                         choices = ids,
                         selected = intersect(isolate(input$initiative), ids))
  }, ignoreNULL = FALSE)
  output$campaign_title <- renderText(paste(game()$name, '—', game()$system))
  output$character_fields <- renderUI({
    e <- engine()
    tagList(
      if (!kitten())
        numericInput('hp', e$health, 10, min = 1)
      else
        helpText('Maximum Hearts = Strong + Smart; Furr-endship = Cute.'),
      if (!kitten())
        numericInput('armor', e$defense, if (e$low)
          0
          else
            10, min = 0),
      lapply(e$stats, function(s)
        numericInput(
          paste0('stat_', s),
          s,
          e$defaultstat,
          min = 1,
          max = e$maxstat
        )),
      if (e$low)
        tagList(
          numericInput('gift', 'Maximum Gift Dice', 1, min = 0),
          numericInput('heart', 'Maximum Heart Dice', 1, min =
                         0)
        )
    )
  })
  read_character <- function() {
    if (!nzchar(trimws(input$name))) {
      showNotification('Enter a character name.', type = 'error')
      req(FALSE)
    }
    e <- engine()
    stats <- setNames(lapply(e$stats, function(s)
      whole(input[[paste0('stat_', s)]], 1, e$maxstat, s)), e$stats)
    new_character(
      trimws(input$name),
      input$role,
      whole(input$level, 1, 20, 'Level'),
      if (kitten())
        stats$Strong + stats$Smart
      else
        whole(input$hp, 1, label = e$health),
      if (kitten())
        0
      else
        whole(input$armor, label = e$defense),
      stats,
      if (princess())
        whole(input$gift)
      else
        0,
      if (kitten())
        stats$Cute
      else if (princess())
        whole(input$heart)
      else
        0,
      input$bio
    )
  }
  observeEvent(input$add, {
    p <- read_character()
    g <- game()
    if (p$name %in% names(g$party)) {
      showNotification('Choose a unique name.', type = 'error')
      return()
    }
    g$party[[p$name]] <- p
    game(log_event(g, paste('Added', p$name)))
  })
  observeEvent(input$edit, {
    p <- actor()
    updateTextInput(session, 'name', value = p$name)
    updateSelectInput(session, 'role', selected = p$role)
    updateNumericInput(session, 'level', value = p$level)
    updateNumericInput(session, 'hp', value = p$maxhp)
    updateNumericInput(session, 'armor', value = p$armor)
    updateTextAreaInput(session, 'bio', value = p$notes)
    for (s in names(p$stats))
      updateNumericInput(session, paste0('stat_', s), value = p$stats[[s]])
    if (engine()$low) {
      updateNumericInput(session, 'gift', value = p$maxgift)
      updateNumericInput(session, 'heart', value = p$maxheart)
    }
  })
  observeEvent(input$update, {
    old <- actor()
    p <- read_character()
    if (p$name != old$name) {
      showNotification('Names cannot be changed in this version.')
      return()
    }
    p$hp <- min(old$hp, p$maxhp)
    p$gift <- min(old$gift, p$maxgift)
    p$heart <- min(old$heart, p$maxheart)
    change(old$name, function(x)
      p, paste('Updated', p$name))
    last(NULL)
  })
  observeEvent(input$remove, {
    p <- actor()
    g <- game()
    g$party[[p$name]] <- NULL
    # Keep the current turn on the same character when someone leaves the order.
    i <- match(p$name, g$order)
    if (!is.na(i)) {
      g$order <- g$order[-i]
      if (i < g$turn)
        g$turn <- g$turn - 1L
      if (g$turn > length(g$order))
        g$turn <- 1L
    }
    game(log_event(g, paste('Removed', p$name)))
    last(NULL)
  })
  output$sheet <- renderText({
    p <- actor()
    paste(c(
      p$name,
      paste('Level', p$level),
      paste(engine()$health, p$hp, '/', p$maxhp),
      if (engine()$kind == 'd20') {
        v <- as.integer(unlist(p$stats))
        sprintf('%s %d (%+d)', names(p$stats), v, as.integer(floor((v - 10) / 2)))
      } else
        paste(names(p$stats), unlist(p$stats)),
      if (engine()$low)
        c(
          paste('Gift:', p$gift, '/', p$maxgift),
          paste('Heart:', p$heart, '/', p$maxheart)
        ),
      if (kitten())
        paste('Furr-endship:', p$heart, '/', p$maxheart),
      p$notes
    ),
    collapse = '\n')
  })
  party_table <- reactive({
    g <- game()
    if (!length(g$party))
      return(NULL)
    current <- if (length(g$order))
      g$order[g$turn]
    else
      ''
    do.call(rbind, lapply(g$party, function(p) {
      d <- data.frame(
        Name = p$name,
        Role = p$role,
        HP = sprintf('%d / %d', as.integer(p$hp), as.integer(p$maxhp))
      )
      if (length(g$order))
        d <- cbind(Turn = if (identical(p$name, current)) '>>' else '', d)
      if (!kitten())
        d$Defense <- p$armor
      if (princess()) {
        d$Gift <- sprintf('%d / %d', as.integer(p$gift), as.integer(p$maxgift))
        d$Heart <- sprintf('%d / %d', as.integer(p$heart), as.integer(p$maxheart))
      }
      if (kitten())
        d[['Furr-endship']] <- sprintf('%d / %d', as.integer(p$heart), as.integer(p$maxheart))
      d$Status <- if (p$hp <= 0) 'DOWN' else ''
      d
    }))
  })
  output$party <- renderTable(party_table())
  output$combat <- renderTable(party_table())
  # Single damage path so armor reduction (P&P) applies the same everywhere.
  deal_damage <- function(id, raw, ignore_armor = FALSE) {
    req(id)
    p <- game()$party[[id]]
    req(p)
    a <- if (engine()$low && !ignore_armor)
      max(0, raw - p$armor)
    else
      raw
    change(id, function(p) {
      p$hp <- max(0, p$hp - a)
      p
    }, paste(id, 'takes', a, 'damage', if (a != raw)
      paste0('(', raw, ' before armor)')))
  }
  observeEvent(input$hurt, {
    deal_damage(input$actor, whole(input$amount, label = 'Damage amount'))
  })
  observeEvent(input$heal, {
    a <- whole(input$amount, label = 'Healing amount')
    change(input$actor, function(p) {
      p$hp <- min(p$maxhp, p$hp + a)
      p
    }, paste(input$actor, 'heals', a))
  })
  observeEvent(input$rest, {
    change(input$actor, function(p) {
      if (kitten())
        p$hp <- min(p$maxhp, p$hp + 1L)
      else {
        p$hp <- p$maxhp
        p$gift <- p$maxgift
        p$heart <- p$maxheart
      }
      p
    }, paste(input$actor, 'rests'))
    last(NULL)
  })
  output$roll_controls <- renderUI({
    e <- engine()
    tagList(fluidRow(
      column(4, selectInput('action', 'Action', e$actions)),
      column(4, selectInput('stat', 'Attribute', e$stats)),
      column(4, selectInput(
        'mode',
        'Roll mode',
        c('Normal', 'Advantage', 'Disadvantage')
      ))
    ),
    fluidRow(
      column(
        6,
        if (kitten())
          numericInput(
            'dc',
            'Successes required',
            1,
            min = 1,
            max = 4
          )
        else if (!e$low)
          numericInput('dc', 'DC / target AC', 12, min = 1)
      ),
      column(
        6,
        if (!kitten())
          numericInput(
            'bonus',
            if (e$low)
              'Adjustment to roll (negative helps)'
            else
              'Additional bonus (incl. proficiency)',
            0
          )
      )
    ))
  })
  observeEvent(input$roll, {
    p <- actor()
    e <- engine()
    req(input$action %in% e$actions,
        input$stat %in% e$stats,
        input$mode)
    stat <- input$stat
    if (e$low &&
        input$action != 'Virtue test')
      stat <- if (input$action == 'Melee attack')
        'Resolve'
    else
      'Grace'
    r <- e$test(
      p$stats[[stat]],
      if (e$low)
        0
      else if (kitten())
        whole(input$dc, 1, 4, 'Successes required')
      else
        whole(input$dc, 1, label = 'DC / target AC'),
      if (kitten())
        0
      else
        whole(input$bonus, -100, 100, 'Bonus'),
      input$mode,
      input$action,
      obtain(test_count(), if (kitten())
        6
        else
          20, 'manual_test')
    )
    r$source <- source_label()
    if (kitten() &&
        input$action == 'Open / opposed roll') {
      r$target <- 0L
      r$success <- TRUE
    }
    r$actor <- p$name
    r$action <- input$action
    r$helpers <- character()
    r$stat <- stat
    last(r)
    game(log_event(
      game(),
      paste(
        r$source,
        p$name,
        stat,
        input$action,
        ':',
        paste(r$dice, collapse = ', '),
        '|',
        r$total,
        'vs',
        r$target,
        if (kitten() &&
            r$target == 0)
          'open result'
        else if (r$success)
          'success'
        else if (kitten() && r$total > 0)
          'partial'
        else
          'failure'
      )
    ))
  })
  output$outcome <- renderText({
    r <- last()
    if (is.null(r))
      return('Ready to roll.')
    if (kitten())
      return(
        paste(
          r$source,
          r$actor,
          r$stat,
          r$action,
          '\nDice:',
          paste(r$dice, collapse = ', '),
          '\nSuccesses:',
          r$total,
          if (r$target > 0)
            paste('/ required:', r$target)
          else
            '(GM compares or interprets)',
          '\n',
          if (r$target == 0)
            'Open result'
          else if (r$success)
            'SUCCESS'
          else if (r$total > 0)
            'PARTIAL: fail safely or succeed with a complication'
          else
            'FAILURE',
          if (r$critical)
            '\nTriple: favorable side effect'
          else
            ''
        )
      )
    paste(
      r$source,
      r$actor,
      r$stat,
      r$action,
      '\nDice:',
      paste(r$dice, collapse = ', '),
      '\nTotal:',
      r$total,
      ' Target:',
      r$target,
      '\n',
      if (r$success)
        'SUCCESS'
      else
        'FAILURE',
      if (r$critical)
        '— Critical (GM resolves effect)'
      else
        ''
    )
  })
  output$special <- renderUI({
    r <- last()
    if (kitten())
      return(
        tagList(
          actionButton('friend_gain', 'Recover 1 Furr-endship'),
          actionButton('friend_spend', 'Spend 1 Furr-endship (manual)'),
          if (!is.null(r))
            tagList(
              selectInput(
                'reroll_index',
                'Die to reroll',
                setNames(seq_along(r$dice), paste(seq_along(r$dice), ':', r$dice))
              ),
              if (manual())
                textInput('manual_reroll', 'Physical reroll (one d6)'),
              actionButton('reroll', 'Reroll selected die (GM permits)'),
              selectInput(
                'friend_helper',
                'Spend Furr-endship from',
                choices = names(game()$party),
                selected = r$actor
              ),
              actionButton('friend_help', 'Add 1 success')
            ),
          selectInput(
            'hug_target',
            'Hug recipient',
            setdiff(names(game()$party), input$actor)
          ),
          actionButton('hug', 'Hug (1 Furr-endship for 1 Heart)'),
          helpText(
            'Rest restores 1 Heart. Furr-endship recovery and spell availability are adjudicated by the GM.'
          )
        )
      )
    if (!princess())
      return(NULL)
    tagList(
      numericInput('gift_n', 'Gift Dice to invoke', 1, min = 1),
      if (manual())
        textInput('manual_gift', 'Physical Gift Dice (d6 values)'),
      actionButton('gift_roll', 'Invoke Gift'),
      numericInput('heart_n', 'Heart Dice for picnic', 1, min = 1),
      if (manual())
        textInput('manual_picnic', 'Physical picnic dice (d4 values)'),
      actionButton('picnic', 'Picnic / heal'),
      if (!is.null(r) && !r$success &&
          r$action == 'Virtue test')
        tagList(
          selectInput('helper', 'Friend helping', setdiff(
            names(game()$party), c(r$actor, r$helpers)
          )),
          if (manual())
            textInput('manual_help', 'Physical Heart Die (one d4)'),
          actionButton('help', 'Spend Heart Die')
        )
    )
  })
  observeEvent(input$friend_gain, {
    req(kitten())
    p <- actor()
    change(p$name, function(p) {
      p$heart <- min(p$maxheart, p$heart + 1L)
      p
    }, paste(p$name, 'recovers Furr-endship'))
  })
  observeEvent(input$friend_spend, {
    req(kitten())
    p <- actor()
    req(p$heart > 0)
    change(p$name, function(p) {
      p$heart <- p$heart - 1L
      p
    }, paste(p$name, 'spends Furr-endship'))
  })
  revise_pool <- function(r, x, extra) {
    z <- kitten_result(x, r$score, r$target, extra)
    for (k in c('actor', 'stat', 'action', 'helpers', 'source'))
      z[[k]] <- r[[k]]
    z
  }
  observeEvent(input$reroll, {
    req(kitten())
    r <- last()
    req(r)
    i <- as.integer(input$reroll_index)
    req(i %in% seq_along(r$dice))
    x <- r$dice
    x[i] <- obtain(1, 6, 'manual_reroll')
    z <- revise_pool(r, x, r$extra)
    last(z)
    game(log_event(
      game(),
      paste(
        source_label(),
        r$actor,
        'rerolls:',
        paste(x, collapse = ', '),
        'successes:',
        z$total
      )
    ))
  })
  observeEvent(input$friend_help, {
    req(kitten())
    r <- last()
    req(r, r$total < 4)
    id <- input$friend_helper
    p <- game()$party[[id]]
    req(p)
    if (p$heart < 1) {
      showNotification(paste(id, 'has no Furr-endship left.'), type = 'warning')
      return()
    }
    z <- revise_pool(r, r$dice, r$extra + 1L)
    last(z)
    change(id, function(p) {
      p$heart <- p$heart - 1L
      p
    }, paste(id, 'adds a success for', r$actor, '— total', z$total))
  })
  observeEvent(input$hug, {
    req(kitten())
    p <- actor()
    id <- input$hug_target
    req(id, id != p$name, p$heart > 0)
    g <- game()
    q <- g$party[[id]]
    req(q, q$hp < q$maxhp)
    p$heart <- p$heart - 1L
    q$hp <- q$hp + 1L
    g$party[[p$name]] <- p
    g$party[[id]] <- q
    game(log_event(g, paste(p$name, 'hugs', id)))
  })
  observeEvent(input$gift_roll, {
    p <- actor()
    req(engine()$low)
    if (p$gift < 1) {
      showNotification(paste(p$name, 'has no Gift Dice left.'), type = 'warning')
      return()
    }
    n <- whole(input$gift_n, 1, p$gift, 'Gift Dice to invoke')
    x <- obtain(n, 6, 'manual_gift')
    change(p$name, function(p) {
      p$gift <- p$gift - sum(x >= 4)
      p
    }, paste(
      source_label(),
      p$name,
      'Gift:',
      paste(x, collapse = ', '),
      'sum',
      sum(x),
      if (anyDuplicated(x))
        'MISHAP: consult Gift table'
      else
        ''
    ))
    free(paste(
      'Gift dice:',
      paste(x, collapse = ', '),
      '| Sum:',
      sum(x),
      '| Spent:',
      sum(x >= 4),
      if (anyDuplicated(x))
        '| MISHAP'
      else
        ''
    ))
  })
  observeEvent(input$picnic, {
    p <- actor()
    req(engine()$low)
    if (p$heart < 1) {
      showNotification(paste(p$name, 'has no Heart Dice left.'), type = 'warning')
      return()
    }
    n <- whole(input$heart_n, 1, p$heart, 'Heart Dice for picnic')
    x <- obtain(n, 4, 'manual_picnic')
    change(p$name, function(p) {
      p$heart <- p$heart - n
      p$hp <- min(p$maxhp, p$hp + sum(x))
      p
    }, paste(
      source_label(),
      p$name,
      'picnic dice:',
      paste(x, collapse = ', '),
      'healing',
      sum(x)
    ))
  })
  observeEvent(input$help, {
    r <- last()
    req(engine()$low,
        !is.null(r),
        !r$success,
        r$action == 'Virtue test')
    id <- input$helper
    req(id, !id %in% c(r$actor, r$helpers))
    p <- game()$party[[id]]
    req(p, p$heart > 0)
    x <- obtain(1, 4, 'manual_help')
    r$total <- r$total - x
    r$success <- r$total <= r$target
    r$helpers <- c(r$helpers, id)
    last(r)
    change(id, function(p) {
      p$heart <- p$heart - 1
      p
    }, paste(
      source_label(),
      id,
      'helps',
      r$actor,
      'by',
      x,
      if (r$success)
        '— success!'
      else
        '— still failed'
    ))
  })
  observeEvent(input$free_roll, {
    x <- obtain(whole(input$n, 1, 100, 'Dice'),
                as.integer(input$sides),
                'manual_free')
    msg <- paste(source_label(), paste(x, collapse = ', '), '| Total:', sum(x))
    free(msg)
    game(log_event(game(), msg))
  })
  output$free_result <- renderText(free())
  observeEvent(input$record, {
    req(nzchar(input$event))
    game(log_event(game(), input$event))
    updateTextInput(session, 'event', value = '')
  })
  observeEvent(input$start, {
    g <- game()
    ids <- as.character(input$initiative)
    if (!length(ids) ||
        !all(ids %in% names(g$party))) {
      showNotification('Pick at least one character for initiative.', type = 'error')
      return()
    }
    g$order <- ids
    g$turn <- 1L
    g$round <- 1L
    game(log_event(g, 'Encounter started'))
    updateSelectInput(session, 'actor', selected = ids[1])
  })
  observeEvent(input$end, {
    g <- game()
    g$order <- character()
    g$turn <- 1L
    game(log_event(g, 'Encounter ended'))
  })
  observeEvent(input$archive_scene, {
    g <- game()
    req(nzchar(trimws(g$scene)))
    g$scenes <- c(g$scenes, list(list(
      time = format(Sys.time()), text = g$scene
    )))
    g$scene <- ''
    game(log_event(g, 'Scene archived'))
    updateTextAreaInput(session, 'scene', value = '')
  })
  observeEvent(input$archive_notes, {
    g <- game()
    req(nzchar(trimws(g$notes)))
    g <- archive_notes(g)
    game(log_event(g, 'Notes archived'))
    updateTextAreaInput(session, 'notes', value = '')
  })
  output$archived_notes <- renderText(paste(vapply(rev(game()$notes_archive), function(x)
    paste(x$time, x$text, sep = '\n'), character(1)), collapse = '\n\n'))
  output$scenes <- renderText(paste(
    vapply(game()$scenes, function(x)
      paste(x$time, x$text, sep = '\n'), character(1)),
    collapse = '\n\n'
  ))
  observeEvent(input$next_turn, {
    g <- game()
    req(length(g$order))
    g$turn <- g$turn + 1L
    if (g$turn > length(g$order)) {
      g$turn <- 1L
      g$round <- g$round + 1L
    }
    game(g)
    updateSelectInput(session, 'actor', selected = g$order[g$turn])
  })
  output$turn <- renderText({
    g <- game()
    if (!length(g$order))
      'No encounter running'
    else
      paste('Round', g$round, '—', g$order[g$turn])
  })
  observeEvent(input$apply_damage, {
    id <- input$victim
    req(id)
    p <- game()$party[[id]]
    req(p)
    deal_damage(id, whole(input$damage, label = 'Raw damage'), isTRUE(input$ignore_armor))
  })
  output$journal <- renderText(paste(rev(game()$log), collapse = '\n'))
  output$save <- downloadHandler(
    filename = function()
      paste0(gsub('[^a-zA-Z0-9_-]', '_', game()$name), '.json'),
    content = function(file)
      jsonlite::write_json(game(), file, auto_unbox = TRUE, pretty = TRUE)
  )
  load_campaign <- function(path) {
    tryCatch({
      g <- jsonlite::read_json(path, simplifyVector = FALSE)
      stopifnot(
        is.list(g),
        g$system %in% names(engines),
        is.character(g$name),
        is.list(g$party),
        is.character(g$scene),
        is.character(g$notes)
      )
      g$log <- as.character(unlist(g$log))
      g$order <- as.character(unlist(g$order))
      stopifnot(all(g$order %in% names(g$party)),
                g$turn >= 1,
                g$turn <= max(1, length(g$order)))
      for (p in g$party)
        stopifnot(all(engines[[g$system]]$stats %in% names(p$stats)),
                  is.numeric(p$hp),
                  is.numeric(p$maxhp))
      sync(g)
      TRUE
    }, error = function(e) {
      showNotification('Invalid campaign file.', type = 'error')
      FALSE
    })
  }
  observeEvent(input$load, load_campaign(input$load$datapath))
  observeEvent(input$resume, {
    paths <- save_files()
    if (!length(paths)) {
      showNotification('No autosaves found yet.', type = 'warning')
      return()
    }
    if (load_campaign(paths[1]))
      showNotification(paste('Resumed', game()$name))
  })
}
stopifnot(identical(
  names(engines),
  c('D&D 5e', 'Perils & Princesses', 'Dungeons & Kittens')
))
shinyApp(ui, server)

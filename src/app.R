library(shiny)

# RULE ENGINES -----------------------------------------------------------
dice <- function(n = 1, sides = 20) sample.int(sides, n, replace = TRUE)
d20 <- function(mode, low = FALSE, rolls = NULL) {
  x <- if (is.null(rolls)) dice(if (mode == 'Normal') 1 else 2) else rolls
  list(
    dice = x,
    value = if (mode == 'Normal') {
      x[1]
    } else if (xor(mode == 'Advantage', low)) {
      max(x)
    } else {
      min(x)
    }
  )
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
      result(
        r,
        total,
        target,
        if (attack && r$value == 1) {
          FALSE
        } else if (attack && r$value == 20) {
          TRUE
        } else {
          total >= target
        },
        attack && r$value == 20
      )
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
        (action %in% c('Melee attack', 'Ranged attack') && r$value == 1) ||
          (action == 'Defend' && r$value == 20)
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
    test = function(score, target, bonus, mode, action, rolls = NULL) {
      x <- if (is.null(rolls)) {
        dice(switch(mode, Normal = 3L, Advantage = 4L, Disadvantage = 2L), 6)
      } else {
        rolls
      }
      kitten_result(x, score, target, 0L)
    }
  )
)
kitten_result <- function(x, score, target, extra = 0L) {
  total <- min(4L, sum(x <= score) + extra)
  r <- result(list(dice = x), total, target, total >= target, any(table(x) >= 3L))
  r$score <- score
  r$extra <- extra
  r
}
new_game <- function(system, name) {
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
    notes_archive = list(),
    # Scene bookkeeping for the wizard. A session is just a series of scenes,
    # so the scene — not the session — is the unit of play.
    scene_count = 0L,
    scene_kind = '',
    scene_title = '',
    scene_opening = '',
    scene_log = character()
  )
}
new_character <- function(name, role, level, hp, armor, stats, gift, heart, notes) {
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
      'body{max-width:1200px;margin:auto;background:#faf9f6} .well{background:#f2efe8} .btn{margin-bottom:5px} pre{white-space:pre-wrap} .wizard-progress{font-weight:600;margin:6px 0 2px} .wizard-steps{margin:0 0 10px;font-size:0.95em;color:#8a8578;letter-spacing:0.02em} .wizard-steps .current{color:#333;font-weight:700} .wizard-steps .done{color:#4a7a4a} .wizard-hp{font-weight:700;margin-right:6px;white-space:nowrap} .wizard-hp.low{color:#b03030} .quick{margin:2px 6px 2px 0} .quick-dmg{border-color:#b03030;color:#b03030} .quick-dmg:hover{background:#f7e6e6} .quick-heal{border-color:#3d7a3d;color:#3d7a3d} .quick-heal:hover{background:#e6f2e6} .wizard-tips ul{margin-top:4px}'
    )
  )),
  titlePanel('Family Adventures — GM Companion'),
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
        'Pick a rule set and a name, then New campaign — or load a saved file. A session is a chain of scenes: the wizard walks you through one at a time.'
      ),
      actionButton('new', 'New campaign', class = 'btn-primary'),
      downloadButton('save', 'Save campaign'),
      fileInput('load', 'Load campaign (.json)', accept = '.json'),
      actionButton('resume', 'Resume last autosave'),
      textOutput('autosave_status'),
      hr(),
      tags$strong(textOutput('campaign_title')),
      textOutput('system_hint'),
      selectInput('actor', 'Active character', NULL),
      verbatimTextOutput('sheet'),
      numericInput('amount', 'Damage / healing amount', 1, min = 0, step = 1),
      actionButton('hurt', 'Damage'),
      actionButton('heal', 'Heal'),
      actionButton('rest', 'Rest / recovery'),
      hr(),
      tags$strong('Quick HP'),
      uiOutput('quick_actions_adventure')
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        id = 'main_tabs',
        tabPanel(
          'Session Wizard',
          uiOutput('wizard_bar'),
          uiOutput('wizard_panel'),
          hr(),
          uiOutput('wizard_nav')
        ),
        tabPanel(
          'Adventure',
          br(),
          textAreaInput('scene', 'Current scene', '', rows = 4, width = '100%'),
          actionButton('archive_scene', 'Archive scene'),
          radioButtons(
            'dice_source',
            'Dice source',
            c('Digital dice' = 'digital', 'Manual roll (physical dice)' = 'manual'),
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
            column(4, numericInput('n', 'Dice', 1, min = 1, max = 100)),
            column(
              4,
              selectInput(
                'sides',
                'Die',
                c(4, 6, 8, 10, 12, 20, 100),
                selected = 6
              )
            ),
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
          textAreaInput('notes', 'GM notes / quests', '', rows = 8, width = '100%'),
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
  autosave_dir <- getOption(
    'familydnd.autosave_dir',
    Sys.getenv('FAMILYDND_AUTOSAVE_DIR', file.path(getwd(), 'autosaves'))
  )
  autosave_dir <- normalizePath(path.expand(autosave_dir), winslash = '/', mustWork = FALSE)
  dir.create(autosave_dir, showWarnings = FALSE, recursive = TRUE)
  archive_notes <- function(g) {
    if (is.null(g$notes_archive)) {
      g$notes_archive <- list()
    }
    if (length(g$notes) == 1L && nzchar(trimws(g$notes))) {
      g$notes_archive <- c(
        g$notes_archive,
        list(list(
          time = format(Sys.time()),
          text = g$notes
        ))
      )
      g$notes <- ''
    }
    g
  }
  normalize <- function(g) {
    if (is.null(g$scenes)) {
      g$scenes <- list()
    }
    if (is.null(g$notes_archive)) {
      g$notes_archive <- list()
    }
    g$log <- as.character(unlist(g$log))
    g$order <- as.character(unlist(g$order))
    g$scene_log <- as.character(unlist(g$scene_log))
    g$scene_count <- as.integer(if (is.null(g$scene_count)) 0L else g$scene_count)
    for (k in c('scene_kind', 'scene_title', 'scene_opening')) {
      if (is.null(g[[k]])) {
        g[[k]] <- ''
      }
    }
    g
  }
  # Versioned snapshots avoid replacing a file that Dropbox or Windows has open.
  save_files <- function() {
    paths <- list.files(autosave_dir, pattern = '^snapshot-.*[.]json$', full.names = TRUE)
    if (length(paths)) {
      paths <- paths[order(file.info(paths)$mtime, basename(paths), decreasing = TRUE)]
    }
    paths
  }
  # Always open a blank campaign; saved files are loaded only by choice.
  default_game <- new_game('D&D 5e', 'New Adventure')
  game <- reactiveVal(default_game)
  campaign_active <- FALSE
  status <- reactiveVal('Ready — create or load a campaign. Autosave begins with play.')
  output$autosave_status <- renderText(paste0(status(), ' (folder: ', autosave_dir, ')'))

  # SESSION WIZARD --------------------------------------------------------
  # A self-contained pass through a session: opening, the party, then one or more
  # scenes. A scene is the unit of play — its kind (exposition, decision, fight
  # or free play) decides which tools appear — and the table chooses when a
  # scene ends, which leads either to another scene or to ending the session.
  wizard_step <- reactiveVal('open')
  wizard_running <- reactiveVal(FALSE)
  step_names <- reactive({
    c(
      'Open the session' = 'open',
      'The party' = 'party',
      'Set the scene' = 'begin',
      'Play the scene' = 'play',
      'End the scene' = 'end'
    )
  })
  active_steps <- reactive({
    s <- c('open')
    if (length(game()$party)) {
      s <- c(s, 'party')
    }
    # A scene counts as under way once it has a kind, whether or not the GM
    # has written the opening narration yet.
    if (nzchar(game()$scene_kind %||% '')) {
      s <- c(s, 'play')
    }
    c(s, 'begin', 'end')
  })
  # Walk by position, never by name: a stale step id clamps to the first step
  # instead of blowing up on a lookup.
  step_index <- reactive({
    s <- active_steps()
    i <- match(wizard_step(), s, nomatch = NA_integer_)
    if (is.na(i)) {
      return(1L)
    }
    min(max(i, 1L), length(s))
  })
  output$wizard_bar <- renderUI({
    if (!wizard_running()) {
      return(NULL)
    }
    s <- active_steps()
    i <- step_index()
    labels <- step_names()
    # Label comes from the name lookup, guarded so a stale step id can't error.
    label_at <- function(k) {
      v <- unname(labels[s[k]])
      if (is.null(v) || is.na(v)) '…' else v
    }
    crumbs <- tags$div(
      class = 'wizard-steps',
      lapply(
        seq_along(s),
        function(k) {
          cls <- if (k < i) {
            'done'
          } else if (k == i) {
            'current'
          } else {
            NULL
          }
          tags$span(class = cls, if (k > 1L) '  ›  ' else NULL, label_at(k))
        }
      )
    )
    tagList(
      tags$div(
        class = 'wizard-progress',
        paste('Step', i, 'of', length(s), '—', labels[s[i]])
      ),
      crumbs,
      tags$progress(value = i, max = length(s), style = 'width:100%;height:8px')
    )
  })
  output$wizard_nav <- renderUI({
    if (!wizard_running()) {
      return(NULL)
    }
    tagList(
      actionButton('wizard_next', 'Next ›', class = 'btn-primary'),
      actionButton('wizard_back', '‹ Back', disabled = step_index() == 1L),
      actionButton('wizard_skip', 'Skip'),
      actionButton('wizard_close', 'Leave the wizard', class = 'btn-default')
    )
  })
  # One body per step id; output$wizard_panel shows the current one.
  wizard_steps <- reactive({
    list(
      open = render_wizard_open(),
      party = render_wizard_party(),
      begin = render_wizard_begin(),
      play = render_wizard_play(),
      end = render_wizard_end()
    )
  })
  render_wizard_open <- reactive({
    g <- game()
    tagList(
      h3('Open the session'),
      p(
        'Playing ',
        tags$strong(g$system),
        ' — ',
        tags$strong(g$name),
        '. Everything here saves as you go, even if the browser closes.'
      ),
      if (length(g$party)) {
        p('The party is already set up. Press Next › to set the scene.')
      } else {
        tagList(
          p(
            'Who is playing? Give each player a name and their score in each ability; you can change it later.'
          ),
          hr(),
          h4('Add a character'),
          textInput('wizard_name', 'Name'),
          selectInput(
            'wizard_role',
            'Role',
            c('Hero', 'NPC', 'Enemy'),
            # A blank name means a player character; anything typed looks like an NPC.
            selected = if (nzchar(trimws(isolate(input$wizard_name) %||% ''))) 'NPC' else 'Hero'
          ),
          wizard_character_fields(),
          actionButton('wizard_add_character', 'Add to the party', class = 'btn-primary')
        )
      },
      hr(),
      h4('In play'),
      wizard_party_status(),
      hr(),
      h4('Quick reference'),
      tags$div(class = 'wizard-tips', tips_for_game()),
      if (nzchar(trimws(g$notes))) {
        tagList(
          hr(),
          h4('Notes from before'),
          verbatimTextOutput('wizard_notes_echo')
        )
      }
    )
  })
  output$wizard_notes_echo <- renderText(paste(
    vapply(
      rev(utils::head(game()$notes_archive, 3)),
      function(x) paste(x$time, x$text, sep = '\n'),
      character(1)
    ),
    collapse = '\n\n'
  ))
  render_wizard_party <- reactive({
    tagList(
      h3('The party'),
      p('Everyone at the table is in play. Adjust HP with the − / + buttons — nothing to type.'),
      wizard_party_status(),
      if (length(game()$order)) {
        p('Initiative order for this scene:', tags$strong(paste(game()$order, collapse = ' → ')))
      } else {
        p(tags$em('Set the turn order in the next step if the scene involves a fight.'))
      }
    )
  })
  wizard_party_status <- reactive({
    g <- game()
    if (!length(g$party)) {
      return(tags$em('Nobody yet — add a character above.'))
    }
    tagList(
      tableOutput('wizard_party_table'),
      p(tags$em(
        'Damage buttons apply armor automatically for Perils & Princesses.'
      ))
    )
  })
  output$wizard_party_table <- renderTable(party_table())
  quick_actions <- function(g) {
    lapply(names(g$party), function(id) {
      p <- g$party[[id]]
      tagList(
        tags$span(
          class = paste('wizard-hp', if (p$hp <= 0L) 'low'),
          paste0(p$name, ' ', p$hp, '/', p$maxhp)
        ),
        actionButton(
          paste0('quick_hurt_', id),
          '−1',
          class = 'quick quick-dmg btn-sm btn-default',
          title = paste('Deal 1 damage to', p$name)
        ),
        actionButton(
          paste0('quick_heal_', id),
          '+1',
          class = 'quick quick-heal btn-sm btn-default',
          title = paste('Heal 1 for', p$name)
        ),
        actionButton(
          paste0('quick_rest_', id),
          'Rest',
          class = 'quick btn-sm btn-default',
          title = paste(if (kitten()) '+1 HP for' else 'Full rest for', p$name)
        ),
        tags$br()
      )
    })
  }
  output$quick_actions_adventure <- renderUI({
    g <- game()
    if (!length(g$party)) {
      return(tags$em('Add characters on the Characters tab to track HP here.'))
    }
    quick_actions(g)
  })
  # Scene kinds the wizard offers. A session is a chain of these; the table
  # decides when one ends, not the app.
  scene_kinds <- reactive(c(
    'Exposition' = 'exposition',
    'Decision' = 'decision',
    'Fight' = 'fight',
    'Free play' = 'free'
  ))
  render_wizard_begin <- reactive({
    g <- game()
    tagList(
      h3('Set the scene'),
      p('What kind of scene is this? It changes which tools appear as you play.'),
      radioButtons(
        'wizard_scene_kind',
        NULL,
        choices = scene_kinds(),
        selected = isolate(input$wizard_scene_kind) %||% scene_kinds()[[1]],
        inline = TRUE
      ),
      textInput('wizard_scene_title', 'Scene name (optional)', isolate(input$wizard_scene_title)),
      textAreaInput(
        'wizard_opening',
        'Opening narration — read aloud or paraphrase',
        isolate(input$wizard_opening),
        rows = 4,
        width = '100%'
      ),
      p(tags$em(
        '“Start this scene” journals the scene, sets the turn order if it is a fight, and moves you to playing.'
      )),
      actionButton('wizard_start_scene', 'Start this scene', class = 'btn-primary')
    )
  })
  render_wizard_play <- reactive({
    g <- game()
    tagList(
      h3(wizard_scene_heading()),
      wizard_scene_note(),
      hr(),
      wizard_party_status(),
      dice_controls(),
      uiOutput('wizard_dice_result'),
      hr(),
      fluidRow(
        column(6, wizard_journal_panel()),
        column(6, wizard_turn_panel())
      )
    )
  })
  # Roll controls, built the way the Adventure tab builds them (roll_controls)
  # but with wizard_* input ids, so the two streams never share an input.
  dice_controls <- reactive({
    e <- engine()
    tagList(
      checkboxInput(
        'wizard_manual',
        'I am rolling real dice — let me type in what came up',
        value = FALSE
      ),
      selectInput(
        'wizard_who',
        'Who is acting',
        choices = names(game()$party),
        selected = wizard_actor_name()
      ),
      fluidRow(
        column(4, selectInput('wizard_action', 'Action', e$actions)),
        column(4, selectInput('wizard_stat', 'Attribute', e$stats)),
        column(4, selectInput('wizard_mode', 'Roll mode', c('Normal', 'Advantage', 'Disadvantage')))
      ),
      fluidRow(
        column(
          4,
          if (kitten()) {
            numericInput('wizard_dc', 'Successes required', 1, min = 1, max = 4)
          } else if (!e$low) {
            numericInput('wizard_dc', 'DC / target', 12, min = 1)
          }
        ),
        column(
          6,
          if (!kitten()) {
            numericInput(
              'wizard_bonus',
              if (e$low) 'Adjustment to roll (negative helps)' else 'Bonus (incl. proficiency)',
              0
            )
          }
        ),
        column(4, actionButton('wizard_roll', 'Roll test', class = 'btn-primary'))
      ),
      conditionalPanel(
        'input.wizard_manual == true',
        textInput('wizard_manual_test', 'Raw dice that came up (comma or space separated)')
      )
    )
  })
  # How many dice a test needs, mirroring test_count() in the Adventure tab.
  wizard_test_count <- reactive({
    e <- engine()
    if (
      is.null(input$wizard_mode) ||
        !(input$wizard_mode %in% c('Normal', 'Advantage', 'Disadvantage'))
    ) {
      return(1L)
    }
    if (kitten()) {
      switch(input$wizard_mode, Normal = 3L, Advantage = 4L, Disadvantage = 2L)
    } else if (input$wizard_mode == 'Normal') {
      1L
    } else {
      2L
    }
  })
  # Validate raw physical dice the same way obtain() does.
  wizard_manual_dice <- function(n, sides, field) {
    raw <- isolate(input[[field]])
    x <- if (is.null(raw) || !nzchar(trimws(raw))) {
      character()
    } else {
      strsplit(trimws(raw), '[,[:space:]]+')[[1]]
    }
    values <- suppressWarnings(as.numeric(x))
    if (
      length(values) != n ||
        any(!is.finite(values)) ||
        any(values != floor(values) | values < 1 | values > sides)
    ) {
      showNotification(
        sprintf('Enter exactly %d whole die value(s) between 1 and %d.', n, sides),
        type = 'error'
      )
      req(FALSE)
    }
    updateTextInput(session, field, value = '')
    as.integer(values)
  }
  # Which character the wizard is acting for: the "who is acting" box, falling
  # back to the first character in the party.
  wizard_actor_name <- reactive({
    ids <- names(game()$party)
    if (!length(ids)) {
      return('')
    }
    who <- tolower(trimws(isolate(input$wizard_who) %||% ''))
    hit <- ids[tolower(ids) == who]
    if (length(hit)) hit[[1]] else ids[[1]]
  })
  wizard_actor_char <- reactive({
    id <- wizard_actor_name()
    if (!nzchar(id)) NULL else game()$party[[id]]
  })
  output$wizard_dice_result <- renderUI({
    r <- last()
    if (is.null(r)) {
      return(tags$em('No roll yet in this scene.'))
    }
    tagList(
      h4(paste(r$actor, '—', r$action)),
      verbatimTextOutput('wizard_dice_text'),
      wizard_roll_extras()
    )
  })
  output$wizard_dice_text <- renderText({
    r <- last()
    if (is.null(r)) {
      return('')
    }
    if (kitten()) {
      return(paste(
        r$actor,
        r$stat,
        r$action,
        '\nDice:',
        paste(r$dice, collapse = ', '),
        '\nSuccesses:',
        r$total,
        if (r$target > 0) paste('/ required:', r$target) else '(GM compares or interprets)',
        '\n',
        if (r$target == 0) {
          'Open result'
        } else if (r$success) {
          'SUCCESS'
        } else if (r$total > 0) {
          'PARTIAL: fail safely or succeed with a complication'
        } else {
          'FAILURE'
        },
        if (isTRUE(r$critical)) '\nTriple: favorable side effect' else ''
      ))
    }
    paste(
      r$actor,
      r$stat,
      r$action,
      '\nDice:',
      paste(r$dice, collapse = ', '),
      '\nTotal:',
      r$total,
      'Target:',
      r$target,
      '\n',
      if (r$success) 'SUCCESS' else 'FAILURE',
      if (isTRUE(r$critical)) ' — Critical (GM resolves effect)' else ''
    )
  })
  # System-specific post-roll tools, rebuilt for wizard_* inputs.
  wizard_roll_extras <- reactive({
    r <- last()
    if (is.null(r)) {
      return(NULL)
    }
    if (kitten()) {
      return(tagList(
        actionButton('wizard_friend_gain', 'Recover 1 Furr-endship'),
        actionButton(
          'wizard_friend_spend',
          'Spend 1 Furr-endship',
          disabled = wizard_party_pool() < 1L
        ),
        actionButton(
          'wizard_hug',
          'Hug (1 Furr-endship for 1 Heart)',
          disabled = wizard_party_pool() < 1L || wizard_hug_candidate() == ''
        ),
        fluidRow(
          column(
            6,
            selectInput(
              'wizard_hug_target',
              'Hug recipient',
              choices = wizard_hug_candidates(),
              selected = wizard_hug_candidate()
            )
          ),
          column(
            6,
            br(),
            actionButton(
              'wizard_friend_help',
              'Add 1 success',
              disabled = wizard_party_pool() < 1L || is.null(r)
            )
          )
        ),
        if (!is.null(r) && !kitten()) {
          NULL
        } else {
          tagList(
            selectInput(
              'wizard_reroll_index',
              'Die to reroll',
              setNames(seq_along(r$dice), paste(seq_along(r$dice), ':', r$dice))
            ),
            conditionalPanel(
              'input.wizard_manual == true',
              textInput('wizard_manual_reroll', 'Physical reroll (one d6)')
            ),
            actionButton('wizard_reroll', 'Reroll selected die (GM permits)')
          )
        }
      ))
    }
    if (!princess()) {
      return(NULL)
    }
    tagList(
      actionButton('wizard_gift_roll', 'Invoke Gift'),
      numericInput('wizard_gift_n', 'Gift Dice to invoke', 1, min = 1),
      conditionalPanel(
        'input.wizard_manual == true',
        textInput('wizard_manual_gift', 'Physical Gift Dice (d6 values)')
      ),
      actionButton('wizard_picnic', 'Picnic / heal'),
      numericInput('wizard_heart_n', 'Heart Dice for picnic', 1, min = 1),
      conditionalPanel(
        'input.wizard_manual == true',
        textInput('wizard_manual_picnic', 'Physical picnic dice (d4 values)')
      ),
      if (!is.null(r) && !r$success && identical(r$action, 'Virtue test')) {
        tagList(
          selectInput(
            'wizard_helper',
            'Friend helping',
            setdiff(names(game()$party), c(r$actor, r$helpers))
          ),
          conditionalPanel(
            'input.wizard_manual == true',
            textInput('wizard_manual_help', 'Physical Heart Die (one d4)')
          ),
          actionButton('wizard_help', 'Spend Heart Die')
        )
      }
    )
  })
  # Furr-endship of the character the GM is acting for, for button states.
  wizard_party_pool <- reactive({
    p <- wizard_actor_char()
    if (is.null(p)) 0L else as.integer(p$heart)
  })
  wizard_hug_candidates <- reactive(setdiff(names(game()$party), wizard_actor_name()))
  wizard_hug_candidate <- reactive({
    ids <- wizard_hug_candidates()
    if (!length(ids)) '' else ids[[1]]
  })
  # Header for the step currently being played, straight from campaign state.
  wizard_scene_heading <- reactive({
    g <- game()
    bits <- c(g$scene_kind, g$scene_title)
    bits <- bits[nzchar(trimws(bits))]
    if (length(bits)) {
      paste0(bits, collapse = ' — ')
    } else {
      'Playing'
    }
  })
  wizard_scene_note <- reactive({
    g <- game()
    tagList(
      if (nzchar(trimws(g$scene_opening))) {
        tags$div(class = 'wizard-opening', tags$em(g$scene_opening))
      },
      if (!length(g$order)) {
        p(tags$em('No turn order yet — set one below if this scene needs turns.'))
      } else {
        p('Turn order:', tags$strong(paste(g$order, collapse = ' → ')))
      }
    )
  })
  # Character editor for the wizard stream — same fields as read_character()
  # reads in the Characters tab, but with wizard_* ids.
  wizard_character_fields <- reactive({
    e <- engine()
    tagList(
      fluidRow(
        column(6, numericInput('wizard_level', 'Level', 1, min = 1, max = 20)),
        column(
          6,
          if (kitten()) {
            helpText('Max Hearts = Strong + Smart; Furr-endship = Cute.')
          } else {
            numericInput('wizard_hp', e$health, 10, min = 1)
          }
        )
      ),
      fluidRow(
        column(
          6,
          if (kitten()) {
            NULL
          } else {
            numericInput('wizard_armor', e$defense, if (e$low) 0 else 10, min = 0)
          }
        ),
        column(
          6,
          if (princess()) {
            tagList(
              numericInput('wizard_gift', 'Maximum Gift Dice', 1, min = 0),
              numericInput('wizard_heart', 'Maximum Heart Dice', 1, min = 0)
            )
          } else {
            NULL
          }
        )
      ),
      fluidRow(
        lapply(e$stats, function(s) {
          column(
            4,
            numericInput(
              paste0('wizard_stat_', s),
              s,
              e$defaultstat,
              min = 1,
              max = e$maxstat
            )
          )
        })
      ),
      textAreaInput(
        'wizard_bio',
        'Class / Gift, inventory, abilities, conditions',
        '',
        rows = 3,
        width = '100%'
      )
    )
  })
  # One place that turns the wizard's character form into a character.
  wizard_read_character <- function() {
    e <- engine()
    if (!nzchar(trimws(isolate(input$wizard_name) %||% '')) && length(isolate(input$wizard_name))) {
      showNotification('Enter a character name.', type = 'error')
      req(FALSE)
    }
    stats <- setNames(
      lapply(e$stats, function(s) {
        whole(isolate(input[[paste0('wizard_stat_', s)]]), 1, e$maxstat, s)
      }),
      e$stats
    )
    hp <- if (kitten()) {
      stats$Strong + stats$Smart
    } else {
      whole(isolate(input$wizard_hp), 1, label = e$health)
    }
    armor <- if (kitten()) 0 else whole(isolate(input$wizard_armor), label = e$defense)
    gift <- if (princess()) whole(isolate(input$wizard_gift)) else 0
    heart <- if (kitten()) {
      stats$Cute
    } else if (princess()) {
      whole(isolate(input$wizard_heart))
    } else {
      0
    }
    new_character(
      trimws(isolate(input$wizard_name)),
      isolate(input$wizard_role) %||% 'Hero',
      whole(isolate(input$wizard_level), 1, 20, 'Level'),
      hp,
      armor,
      stats,
      gift,
      heart,
      isolate(input$wizard_bio) %||% ''
    )
  }
  wizard_journal_panel <- reactive({
    tagList(
      h4('Notes for this scene'),
      textAreaInput('wizard_scene_notes', NULL, '', rows = 6, width = '100%'),
      actionButton('wizard_record', 'Record event'),
      hr(),
      h4('What happened in this scene'),
      verbatimTextOutput('wizard_journal'),
      hr(),
      textAreaInput(
        'wizard_notes',
        'GM notes / quests for next time',
        '',
        rows = 3,
        width = '100%'
      ),
      actionButton('wizard_archive_notes', 'Archive notes')
    )
  })
  # Turn order and damage: only for fight scenes, but always reachable.
  wizard_turn_panel <- reactive({
    g <- game()
    ids <- as.character(names(g$party))
    tagList(
      h4('Turn order'),
      selectizeInput(
        'wizard_initiative',
        'Who acts, in order (drag to reorder)',
        choices = ids,
        selected = intersect(isolate(input$wizard_initiative), ids)
      ),
      actionButton('wizard_start_encounter', 'Start this turn order'),
      actionButton('wizard_next_turn', 'Next turn ›', class = 'btn-primary'),
      actionButton('wizard_end_encounter', 'End encounter'),
      textOutput('wizard_turn'),
      hr(),
      h4('Damage and healing'),
      quick_actions(g)
    )
  })
  output$wizard_turn <- renderText({
    g <- game()
    if (!length(g$order)) {
      'No encounter running'
    } else {
      paste('Round', g$round, '—', g$order[g$turn])
    }
  })
  output$wizard_journal <- renderText(paste(rev(head(game()$scene_log, 12)), collapse = '\n'))
  render_wizard_end <- reactive({
    g <- game()
    tagList(
      h3('End the scene'),
      if (!nzchar(trimws(g$scene_title)) && g$scene_count == 0L) {
        p(
          'No scene is being played yet. Go back and choose what kind of scene this is, or use the journal below to capture what happened.'
        )
      } else {
        p(
          'This scene is over — the table decides what comes next. “Another scene” starts a fresh one; “End the session” archives your notes and clears the board.'
        )
      },
      hr(),
      fluidRow(
        column(
          6,
          h4('Notes for this scene'),
          textAreaInput('wizard_scene_notes_end', NULL, '', rows = 6, width = '100%'),
          actionButton('wizard_record_end', 'Record event'),
          hr(),
          h4('What happened in this scene'),
          verbatimTextOutput('wizard_journal_end')
        ),
        column(6, wizard_turn_panel())
      ),
      hr(),
      h4('GM notes / quests for next time'),
      textAreaInput('wizard_notes_end', NULL, '', rows = 3, width = '100%'),
      actionButton('wizard_archive_notes_end', 'Archive notes'),
      hr(),
      actionButton('wizard_next_scene', 'Another scene ›', class = 'btn-primary'),
      actionButton('wizard_finish', 'End the session')
    )
  })
  output$wizard_journal_end <- renderText(paste(rev(head(game()$scene_log, 12)), collapse = '\n'))
  output$wizard_panel <- renderUI({
    if (!wizard_running()) {
      return(
        tagList(
          h3('Two ways to run a session'),
          p(
            'The wizard walks you through it: open the session, build the party, then play one scene at a time — exposition, a decision, a fight, or free play. When a scene ends, you decide: another scene, or end the session.'
          ),
          p(tags$em(
            'Prefer to drive it yourself? The Adventure, Characters, Encounters and Journal tabs are the same app without the guide.'
          )),
          actionButton('wizard_open', 'Start the wizard', class = 'btn-primary'),
          actionButton('wizard_use_tabs', 'Use the tabs instead', class = 'btn-default')
        )
      )
    }
    s <- active_steps()
    name <- s[step_index()]
    body <- wizard_steps()[[name]]
    if (is.null(body)) {
      body <- tags$em('Nothing to do in this step.')
    }
    tagList(body)
  })
  tips_for_game <- reactive({
    e <- engine()
    tagList(
      tags$ul(
        tags$li(paste('Ability scores:', paste(e$stats, collapse = ', '))),
        tags$li(paste('Health:', e$health, '| Defense:', e$defense)),
        tags$li(paste('Actions:', paste(e$actions, collapse = ', '))),
        if (length(e$resources)) {
          tags$li(paste('Resources:', paste(e$resources, collapse = ', ')))
        }
      )
    )
  })
  # A non-reactive snapshot also works when the browser disconnects.
  snapshot <- isolate(game())
  persist <- function(g) {
    tryCatch(
      {
        tmp <- tempfile('campaign-', tmpdir = autosave_dir, fileext = '.tmp')
        on.exit(unlink(tmp), add = TRUE)
        jsonlite::write_json(g, tmp, auto_unbox = TRUE, pretty = TRUE)
        # Each completed save has a unique destination; never overwrite latest.json.
        stamp <- gsub('[^0-9]', '', format(Sys.time(), '%Y%m%d%H%M%OS6'))
        dest <- tempfile(paste0('snapshot-', stamp, '-'), tmpdir = autosave_dir, fileext = '.json')
        ok <- FALSE
        for (attempt in seq_len(3L)) {
          ok <- suppressWarnings(file.rename(tmp, dest))
          if (ok) {
            break
          }
          Sys.sleep(0.05 * attempt)
        }
        if (!ok) {
          stop('Cannot publish new autosave; previous saves preserved')
        }
        # Keep five completed saves; locked older files can be cleaned up later.
        paths <- save_files()
        old <- setdiff(paths, c(dest, head(paths[paths != dest], 4L)))
        if (length(old)) {
          suppressWarnings(unlink(old))
        }
        TRUE
      },
      error = function(e) {
        warning('Autosave failed: ', conditionMessage(e))
        FALSE
      }
    )
  }
  observe(snapshot <<- game())
  # Debounced so typing in scene/notes doesn't write a snapshot per keystroke.
  autosave_game <- debounce(game, 3000)
  observe(
    {
      g <- autosave_game()
      # Never rotate existing backups just because an empty app was opened.
      if (!campaign_active && identical(g, default_game)) {
        return()
      }
      campaign_active <<- TRUE
      ok <- persist(g)
      status(
        if (ok) {
          paste('Autosaved', format(Sys.time(), '%H:%M:%S'))
        } else {
          'Autosave failed — download campaign manually'
        }
      )
    },
    priority = -100
  )
  session$onSessionEnded(function() {
    if (!campaign_active && identical(snapshot, default_game)) {
      return()
    }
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
      showNotification(
        sprintf('%s must be a whole number from %s to %s.', label, lo, hi),
        type = 'error'
      )
      req(FALSE)
    }
    as.integer(x)
  }
  manual <- reactive(identical(input$dice_source, 'manual'))
  test_count <- reactive({
    req(input$mode %in% c('Normal', 'Advantage', 'Disadvantage'))
    if (kitten()) {
      switch(input$mode, Normal = 3L, Advantage = 4L, Disadvantage = 2L)
    } else if (input$mode == 'Normal') {
      1L
    } else {
      2L
    }
  })
  output$test_dice_hint <- renderText(paste(
    'Roll',
    test_count(),
    paste0('d', if (kitten()) 6 else 20),
    'and enter every raw die, not the total.'
  ))
  obtain <- function(n, sides, field) {
    if (!manual()) {
      return(dice(n, sides))
    }
    raw <- input[[field]]
    x <- if (is.null(raw) || !nzchar(trimws(raw))) {
      character()
    } else {
      strsplit(trimws(raw), '[,[:space:]]+')[[1]]
    }
    values <- suppressWarnings(as.numeric(x))
    if (
      length(values) != n ||
        any(!is.finite(values)) ||
        any(values != floor(values) | values < 1 | values > sides)
    ) {
      showNotification(
        sprintf(
          'Enter exactly %d whole die value(s) between 1 and %d.',
          n,
          sides
        ),
        type = 'error'
      )
      req(FALSE)
    }
    updateTextInput(session, field, value = '')
    as.integer(values)
  }
  source_label <- function() if (manual()) '[physical dice]' else '[digital dice]'
  # The wizard's own label for the dice it rolls (the wizard has its own toggle).
  wizard_source_label <- function() {
    if (isTRUE(input$wizard_manual)) '[physical dice]' else '[digital dice]'
  }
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
    open_wizard()
  })
  # Open the wizard at the first step that is not already complete.
  open_wizard <- function() {
    wizard_running(TRUE)
    wizard_step(first_open_step())
    updateTabsetPanel(session, 'main_tabs', selected = 'Session Wizard')
  }
  first_open_step <- function() {
    g <- game()
    if (!length(g$party)) {
      'open'
    } else if (!nzchar(g$scene_kind %||% '')) {
      'begin'
    } else {
      'play'
    }
  }
  wizard_move <- function(delta) {
    s <- active_steps()
    i <- min(max(step_index() + delta, 1L), length(s))
    wizard_step(s[i])
    updateTabsetPanel(session, 'main_tabs', selected = 'Session Wizard')
  }
  observeEvent(input$wizard_open, open_wizard(), ignoreInit = TRUE)
  observeEvent(input$wizard_use_tabs, {
    wizard_running(FALSE)
    updateTabsetPanel(session, 'main_tabs', selected = 'Adventure')
  })
  observeEvent(input$wizard_next, wizard_move(1L))
  observeEvent(input$wizard_back, wizard_move(-1L))
  observeEvent(input$wizard_skip, wizard_move(1L))
  observeEvent(input$wizard_close, {
    wizard_running(FALSE)
    updateTabsetPanel(session, 'main_tabs', selected = 'Adventure')
  })
  output$system_hint <- renderText({
    req(input$system)
    if (input$system != system_id()) {
      paste('Selected:', input$system, '— click New campaign to activate.')
    } else if (kitten()) {
      'D&K active: Strong / Smart / Cute; d6 dice pools.'
    } else if (princess()) {
      'P&P active: Resolve / Grace / Wits.'
    } else {
      'D&D active: six ability scores.'
    }
  })
  observeEvent(
    input$scene,
    {
      g <- game()
      g$scene <- input$scene
      game(g)
    },
    ignoreInit = TRUE
  )
  observeEvent(
    input$notes,
    {
      g <- game()
      g$notes <- input$notes
      game(g)
    },
    ignoreInit = TRUE
  )
  # reactiveVal only invalidates when the roster actually changes, so HP edits
  # and log entries don't reset selections made elsewhere (e.g. Next turn).
  party_ids <- reactiveVal(character())
  observe(party_ids(as.character(names(game()$party))))
  known_ids <- character()
  observeEvent(
    party_ids(),
    {
      ids <- party_ids()
      added <- setdiff(ids, known_ids)
      known_ids <<- ids
      keep <- function(x) if (length(x) && x %in% ids) x else head(ids, 1)
      updateSelectInput(
        session,
        'actor',
        choices = ids,
        selected = if (length(added) == 1L) {
          added
        } else {
          keep(isolate(input$actor))
        }
      )
      updateSelectInput(session, 'victim', choices = ids, selected = keep(isolate(input$victim)))
      updateSelectizeInput(
        session,
        'initiative',
        choices = ids,
        selected = intersect(isolate(input$initiative), ids)
      )
    },
    ignoreNULL = FALSE
  )
  output$campaign_title <- renderText(paste(game()$name, '—', game()$system))
  output$character_fields <- renderUI({
    e <- engine()
    tagList(
      if (!kitten()) {
        numericInput('hp', e$health, 10, min = 1)
      } else {
        helpText('Maximum Hearts = Strong + Smart; Furr-endship = Cute.')
      },
      if (!kitten()) numericInput('armor', e$defense, if (e$low) 0 else 10, min = 0),
      lapply(e$stats, function(s) {
        numericInput(paste0('stat_', s), s, e$defaultstat, min = 1, max = e$maxstat)
      }),
      if (e$low) {
        tagList(
          numericInput('gift', 'Maximum Gift Dice', 1, min = 0),
          numericInput('heart', 'Maximum Heart Dice', 1, min = 0)
        )
      }
    )
  })
  read_character <- function() {
    if (!nzchar(trimws(input$name))) {
      showNotification('Enter a character name.', type = 'error')
      req(FALSE)
    }
    e <- engine()
    stats <- setNames(
      lapply(e$stats, function(s) {
        whole(input[[paste0('stat_', s)]], 1, e$maxstat, s)
      }),
      e$stats
    )
    new_character(
      trimws(input$name),
      input$role,
      whole(input$level, 1, 20, 'Level'),
      if (kitten()) stats$Strong + stats$Smart else whole(input$hp, 1, label = e$health),
      if (kitten()) 0 else whole(input$armor, label = e$defense),
      stats,
      if (princess()) whole(input$gift) else 0,
      if (kitten()) {
        stats$Cute
      } else if (princess()) {
        whole(input$heart)
      } else {
        0
      },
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
    for (s in names(p$stats)) {
      updateNumericInput(session, paste0('stat_', s), value = p$stats[[s]])
    }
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
    change(old$name, function(x) p, paste('Updated', p$name))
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
      if (i < g$turn) {
        g$turn <- g$turn - 1L
      }
      if (g$turn > length(g$order)) g$turn <- 1L
    }
    game(log_event(g, paste('Removed', p$name)))
    last(NULL)
  })
  output$sheet <- renderText({
    p <- actor()
    paste(
      c(
        p$name,
        paste('Level', p$level),
        paste(engine()$health, p$hp, '/', p$maxhp),
        if (engine()$kind == 'd20') {
          v <- as.integer(unlist(p$stats))
          sprintf('%s %d (%+d)', names(p$stats), v, as.integer(floor((v - 10) / 2)))
        } else {
          paste(names(p$stats), unlist(p$stats))
        },
        if (engine()$low) {
          c(
            paste('Gift:', p$gift, '/', p$maxgift),
            paste('Heart:', p$heart, '/', p$maxheart)
          )
        },
        if (kitten()) paste('Furr-endship:', p$heart, '/', p$maxheart),
        p$notes
      ),
      collapse = '\n'
    )
  })
  party_table <- reactive({
    g <- game()
    if (!length(g$party)) {
      return(NULL)
    }
    current <- if (length(g$order)) g$order[g$turn] else ''
    do.call(
      rbind,
      lapply(g$party, function(p) {
        d <- data.frame(
          Name = p$name,
          Role = p$role,
          HP = sprintf('%d / %d', as.integer(p$hp), as.integer(p$maxhp))
        )
        if (length(g$order)) {
          d <- cbind(Turn = if (identical(p$name, current)) '>>' else '', d)
        }
        if (!kitten()) {
          d$Defense <- p$armor
        }
        if (princess()) {
          d$Gift <- sprintf('%d / %d', as.integer(p$gift), as.integer(p$maxgift))
          d$Heart <- sprintf('%d / %d', as.integer(p$heart), as.integer(p$maxheart))
        }
        if (kitten()) {
          d[['Furr-endship']] <- sprintf('%d / %d', as.integer(p$heart), as.integer(p$maxheart))
        }
        d$Status <- if (p$hp <= 0) 'DOWN' else ''
        d
      })
    )
  })
  output$party <- renderTable(party_table())
  output$combat <- renderTable(party_table())
  # Single damage path so armor reduction (P&P) applies the same everywhere.
  deal_damage <- function(id, raw, ignore_armor = FALSE) {
    req(id)
    p <- game()$party[[id]]
    req(p)
    a <- if (engine()$low && !ignore_armor) max(0, raw - p$armor) else raw
    change(
      id,
      function(p) {
        p$hp <- max(0, p$hp - a)
        p
      },
      paste(id, 'takes', a, 'damage', if (a != raw) paste0('(', raw, ' before armor)'))
    )
  }
  # Shared by the sidebar and the wizard, so both behave identically.
  hurt_actor <- function(id, raw) {
    deal_damage(id, whole(raw, label = 'Damage amount'))
  }
  heal_actor <- function(id, raw) {
    a <- whole(raw, label = 'Healing amount')
    change(
      id,
      function(p) {
        p$hp <- min(p$maxhp, p$hp + a)
        p
      },
      paste(id, 'heals', a)
    )
  }
  rest_actor <- function(id) {
    change(
      id,
      function(p) {
        if (kitten()) {
          p$hp <- min(p$maxhp, p$hp + 1L)
        } else {
          p$hp <- p$maxhp
          p$gift <- p$maxgift
          p$heart <- p$maxheart
        }
        p
      },
      paste(id, 'rests')
    )
    last(NULL)
  }
  observeEvent(input$hurt, hurt_actor(input$actor, input$amount))
  observeEvent(input$heal, heal_actor(input$actor, input$amount))
  observeEvent(input$rest, rest_actor(input$actor))
  output$roll_controls <- renderUI({
    e <- engine()
    tagList(
      fluidRow(
        column(4, selectInput('action', 'Action', e$actions)),
        column(4, selectInput('stat', 'Attribute', e$stats)),
        column(
          4,
          selectInput(
            'mode',
            'Roll mode',
            c('Normal', 'Advantage', 'Disadvantage')
          )
        )
      ),
      fluidRow(
        column(
          6,
          if (kitten()) {
            numericInput('dc', 'Successes required', 1, min = 1, max = 4)
          } else if (!e$low) {
            numericInput('dc', 'DC / target AC', 12, min = 1)
          }
        ),
        column(
          6,
          if (!kitten()) {
            numericInput(
              'bonus',
              if (e$low) {
                'Adjustment to roll (negative helps)'
              } else {
                'Additional bonus (incl. proficiency)'
              },
              0
            )
          }
        )
      )
    )
  })
  observeEvent(input$roll, {
    p <- actor()
    e <- engine()
    req(input$action %in% e$actions, input$stat %in% e$stats, input$mode)
    stat <- input$stat
    if (e$low && input$action != 'Virtue test') {
      stat <- if (input$action == 'Melee attack') 'Resolve' else 'Grace'
    }
    r <- e$test(
      p$stats[[stat]],
      if (e$low) {
        0
      } else if (kitten()) {
        whole(input$dc, 1, 4, 'Successes required')
      } else {
        whole(input$dc, 1, label = 'DC / target AC')
      },
      if (kitten()) 0 else whole(input$bonus, -100, 100, 'Bonus'),
      input$mode,
      input$action,
      obtain(test_count(), if (kitten()) 6 else 20, 'manual_test')
    )
    r$source <- source_label()
    if (kitten() && input$action == 'Open / opposed roll') {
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
        if (kitten() && r$target == 0) {
          'open result'
        } else if (r$success) {
          'success'
        } else if (kitten() && r$total > 0) {
          'partial'
        } else {
          'failure'
        }
      )
    ))
  })
  output$outcome <- renderText({
    r <- last()
    if (is.null(r)) {
      return('Ready to roll.')
    }
    if (kitten()) {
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
          if (r$target > 0) {
            paste('/ required:', r$target)
          } else {
            '(GM compares or interprets)'
          },
          '\n',
          if (r$target == 0) {
            'Open result'
          } else if (r$success) {
            'SUCCESS'
          } else if (r$total > 0) {
            'PARTIAL: fail safely or succeed with a complication'
          } else {
            'FAILURE'
          },
          if (r$critical) '\nTriple: favorable side effect' else ''
        )
      )
    }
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
      if (r$success) 'SUCCESS' else 'FAILURE',
      if (r$critical) '— Critical (GM resolves effect)' else ''
    )
  })
  output$special <- renderUI({
    r <- last()
    if (kitten()) {
      return(
        tagList(
          actionButton('friend_gain', 'Recover 1 Furr-endship'),
          actionButton('friend_spend', 'Spend 1 Furr-endship (manual)'),
          if (!is.null(r)) {
            tagList(
              selectInput(
                'reroll_index',
                'Die to reroll',
                setNames(seq_along(r$dice), paste(seq_along(r$dice), ':', r$dice))
              ),
              if (manual()) textInput('manual_reroll', 'Physical reroll (one d6)'),
              actionButton('reroll', 'Reroll selected die (GM permits)'),
              selectInput(
                'friend_helper',
                'Spend Furr-endship from',
                choices = names(game()$party),
                selected = r$actor
              ),
              actionButton('friend_help', 'Add 1 success')
            )
          },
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
    }
    if (!princess()) {
      return(NULL)
    }
    tagList(
      numericInput('gift_n', 'Gift Dice to invoke', 1, min = 1),
      if (manual()) textInput('manual_gift', 'Physical Gift Dice (d6 values)'),
      actionButton('gift_roll', 'Invoke Gift'),
      numericInput('heart_n', 'Heart Dice for picnic', 1, min = 1),
      if (manual()) textInput('manual_picnic', 'Physical picnic dice (d4 values)'),
      actionButton('picnic', 'Picnic / heal'),
      if (!is.null(r) && !r$success && r$action == 'Virtue test') {
        tagList(
          selectInput(
            'helper',
            'Friend helping',
            setdiff(
              names(game()$party),
              c(r$actor, r$helpers)
            )
          ),
          if (manual()) textInput('manual_help', 'Physical Heart Die (one d4)'),
          actionButton('help', 'Spend Heart Die')
        )
      }
    )
  })
  observeEvent(input$friend_gain, {
    req(kitten())
    p <- actor()
    change(
      p$name,
      function(p) {
        p$heart <- min(p$maxheart, p$heart + 1L)
        p
      },
      paste(p$name, 'recovers Furr-endship')
    )
  })
  observeEvent(input$friend_spend, {
    req(kitten())
    p <- actor()
    req(p$heart > 0)
    change(
      p$name,
      function(p) {
        p$heart <- p$heart - 1L
        p
      },
      paste(p$name, 'spends Furr-endship')
    )
  })
  revise_pool <- function(r, x, extra) {
    z <- kitten_result(x, r$score, r$target, extra)
    for (k in c('actor', 'stat', 'action', 'helpers', 'source')) {
      z[[k]] <- r[[k]]
    }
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
    change(
      id,
      function(p) {
        p$heart <- p$heart - 1L
        p
      },
      paste(id, 'adds a success for', r$actor, '— total', z$total)
    )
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
    change(
      p$name,
      function(p) {
        p$gift <- p$gift - sum(x >= 4)
        p
      },
      paste(
        source_label(),
        p$name,
        'Gift:',
        paste(x, collapse = ', '),
        'sum',
        sum(x),
        if (anyDuplicated(x)) 'MISHAP: consult Gift table' else ''
      )
    )
    free(paste(
      'Gift dice:',
      paste(x, collapse = ', '),
      '| Sum:',
      sum(x),
      '| Spent:',
      sum(x >= 4),
      if (anyDuplicated(x)) '| MISHAP' else ''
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
    change(
      p$name,
      function(p) {
        p$heart <- p$heart - n
        p$hp <- min(p$maxhp, p$hp + sum(x))
        p
      },
      paste(
        source_label(),
        p$name,
        'picnic dice:',
        paste(x, collapse = ', '),
        'healing',
        sum(x)
      )
    )
  })
  observeEvent(input$help, {
    r <- last()
    req(engine()$low, !is.null(r), !r$success, r$action == 'Virtue test')
    id <- input$helper
    req(id, !id %in% c(r$actor, r$helpers))
    p <- game()$party[[id]]
    req(p, p$heart > 0)
    x <- obtain(1, 4, 'manual_help')
    r$total <- r$total - x
    r$success <- r$total <= r$target
    r$helpers <- c(r$helpers, id)
    last(r)
    change(
      id,
      function(p) {
        p$heart <- p$heart - 1
        p
      },
      paste(
        source_label(),
        id,
        'helps',
        r$actor,
        'by',
        x,
        if (r$success) '— success!' else '— still failed'
      )
    )
  })
  observeEvent(input$free_roll, {
    x <- obtain(whole(input$n, 1, 100, 'Dice'), as.integer(input$sides), 'manual_free')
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

  observeEvent(input$wizard_start_encounter, {
    ids <- as.character(input$wizard_initiative)
    if (!length(ids)) {
      showNotification('Pick at least one character for initiative.', type = 'error')
      return()
    }
    start_encounter(ids)
  })
  observeEvent(input$wizard_next_turn, next_turn())
  # Per-character quick buttons: -1 / +1 HP and full rest, no typing needed.
  # Each button's id encodes its action and target (quick_hurt_<id>).
  observe({
    v <- isolate(input$quick_hurt)
    if (is.null(v)) {
      return()
    }
    id <- sub('^quick_hurt_(.+)$', '\\1', v)
    req(id %in% names(game()$party))
    hurt_actor(id, 1)
  })
  observe({
    v <- isolate(input$quick_heal)
    if (is.null(v)) {
      return()
    }
    id <- sub('^quick_heal_(.+)$', '\\1', v)
    req(id %in% names(game()$party))
    heal_actor(id, 1)
  })
  observe({
    v <- isolate(input$quick_rest)
    if (is.null(v)) {
      return()
    }
    id <- sub('^quick_rest_(.+)$', '\\1', v)
    req(id %in% names(game()$party))
    rest_actor(id)
  })
  # --- wizard: characters, scenes, and the roll path ------------------------
  # Adding a character inside the wizard is the same roster edit the Characters
  # tab makes, so both streams stay in step.
  wizard_add_character <- function() {
    p <- wizard_read_character()
    g <- game()
    if (p$name %in% names(g$party)) {
      showNotification('Choose a unique name.', type = 'error')
      return()
    }
    g$party[[p$name]] <- p
    game(log_event(g, paste('Added', p$name)))
    updateTextInput(session, 'wizard_name', value = '')
    updateTextInput(session, 'wizard_bio', value = '')
    # Jump to the next step only for the first character; the rest get added in place.
    if (length(game()$party) == 1L) {
      wizard_step('begin')
    }
  }
  observeEvent(input$wizard_add_character, wizard_add_character())
  observeEvent(input$wizard_start_scene, {
    g <- game()
    kind <- input$wizard_scene_kind
    if (is.null(kind) || !(kind %in% unname(scene_kinds()))) {
      showNotification('Choose what kind of scene this is.', type = 'error')
      return()
    }
    g$scene_count <- as.integer(g$scene_count) + 1L
    g$scene_kind <- kind
    g$scene_title <- trimws(input$wizard_scene_title %||% '')
    g$scene_opening <- trimws(input$wizard_opening %||% '')
    g$scene <- g$scene_opening
    g$order <- character()
    g$turn <- 1L
    g$round <- 1L
    g$scene_log <- character()
    g <- log_event(
      g,
      paste0(
        'Scene ',
        g$scene_count,
        ' (',
        kind,
        ')',
        if (nzchar(g$scene_title)) paste0(': ', g$scene_title) else ''
      )
    )
    game(g)
    updateTextAreaInput(session, 'scene', value = g$scene)
    # A fight scene wants a turn order, so offer the whole party while they set one.
    if (identical(kind, 'fight') && length(g$party)) {
      updateSelectizeInput(
        session,
        'wizard_initiative',
        choices = as.character(names(g$party))
      )
    }
    # A new scene always starts with a clean scene journal and no encounter.
    last(NULL)
    wizard_step('play')
  })
  # Record an event for the scene in play, without leaving the step.
  wizard_record_event <- function(text) {
    if (!nzchar(trimws(text %||% ''))) {
      return()
    }
    g <- game()
    g$scene_log <- c(g$scene_log, paste(format(Sys.time(), '%H:%M'), trimws(text)))
    game(log_event(g, paste0('[scene] ', trimws(text))))
  }
  observeEvent(input$wizard_record, wizard_record_event(input$wizard_scene_notes))
  observeEvent(input$wizard_record_end, wizard_record_event(input$wizard_scene_notes_end))
  observeEvent(input$wizard_next_scene, {
    g <- game()
    g$scene_opening <- ''
    g$scene_count <- as.integer(g$scene_count) + 1L
    g$order <- character()
    g$turn <- 1L
    g$round <- 1L
    g$scene_log <- character()
    game(g)
    updateTextAreaInput(session, 'scene', value = '')
    wizard_step('begin')
  })
  observeEvent(input$wizard_finish, {
    g <- game()
    g <- archive_notes(g)
    game(log_event(g, paste('Session wrapped —', format(Sys.time(), '%Y-%m-%d %H:%M'))))
    g$order <- character()
    g$turn <- 1L
    g$scene_opening <- ''
    g$scene <- ''
    game(g)
    updateTextAreaInput(session, 'scene', value = '')
    updateTextAreaInput(session, 'notes', value = '')
    updateTextInput(session, 'event', value = '')
    showNotification(
      'Session wrapped — the party and your notes are archived. Next time you can start a fresh scene straight away.',
      type = 'message'
    )
    wizard_step('open')
    updateTabsetPanel(session, 'main_tabs', selected = 'Session Wizard')
  })
  # GM notes typed in the wizard feed the Journal tab's notes box.
  observeEvent(
    input$wizard_notes,
    updateTextAreaInput(session, 'notes', value = input$wizard_notes %||% ''),
    ignoreInit = TRUE
  )
  observeEvent(
    input$wizard_notes_end,
    updateTextAreaInput(session, 'notes', value = input$wizard_notes_end %||% ''),
    ignoreInit = TRUE
  )
  observeEvent(input$wizard_archive_notes, {
    game(archive_notes(game()))
    updateTextAreaInput(session, 'wizard_notes', value = '')
  })
  observeEvent(input$wizard_archive_notes_end, {
    game(archive_notes(game()))
    updateTextAreaInput(session, 'wizard_notes_end', value = '')
  })
  # --- wizard rolls -----------------------------------------------------
  # The wizard rolls with its own inputs, then journals the result and mirrors
  # it onto the campaign log so the Journal tab shows the same story.
  wizard_roll <- function() {
    e <- engine()
    ids <- names(game()$party)
    if (!length(ids)) {
      showNotification('Add a character to the party first.', type = 'error')
      return()
    }
    who <- trimws(input$wizard_who %||% '')
    hit <- ids[tolower(ids) == tolower(who)]
    p <- if (length(hit)) {
      game()$party[[hit[[1]]]]
    } else {
      game()$party[[ids[[1]]]]
    }
    action <- input$wizard_action
    if (is.null(action) || !(action %in% e$actions)) {
      action <- e$actions[[1]]
    }
    stat <- input$wizard_stat
    if (is.null(stat) || !(stat %in% e$stats)) {
      stat <- e$stats[[1]]
    }
    mode <- if (input$wizard_mode %in% c('Normal', 'Advantage', 'Disadvantage')) {
      input$wizard_mode
    } else {
      'Normal'
    }
    if (e$low && !identical(action, 'Virtue test')) {
      stat <- if (identical(action, 'Melee attack')) 'Resolve' else 'Grace'
    }
    target <- if (e$low) {
      0
    } else if (kitten()) {
      whole(input$wizard_dc, 1, 4, 'Successes required')
    } else {
      whole(input$wizard_dc, 1, label = 'DC / target')
    }
    bonus <- if (kitten()) 0 else whole(input$wizard_bonus, -100, 100, 'Bonus')
    x <- if (isTRUE(input$wizard_manual)) {
      wizard_manual_dice(wizard_test_count(), if (kitten()) 6 else 20, 'wizard_manual_test')
    } else {
      dice(wizard_test_count(), if (kitten()) 6 else 20)
    }
    r <- e$test(p$stats[[stat]], target, bonus, mode, action, x)
    r$source <- wizard_source_label()
    if (kitten() && identical(action, 'Open / opposed roll')) {
      r$target <- 0L
      r$success <- TRUE
    }
    r$actor <- p$name
    r$action <- action
    r$stat <- stat
    r$helpers <- character()
    last(r)
    game(log_event(
      game(),
      paste(
        r$source,
        p$name,
        stat,
        action,
        ':',
        paste(r$dice, collapse = ', '),
        '|',
        r$total,
        'vs',
        r$target,
        if (kitten() && r$target == 0) {
          'open result'
        } else if (r$success) {
          'success'
        } else if (kitten() && r$total > 0) {
          'partial'
        } else {
          'failure'
        }
      )
    ))
    updateTextInput(session, 'wizard_manual_test', value = '')
  }
  observeEvent(input$wizard_roll, wizard_roll())
  # The wizard's version of each rule-system tool: same rules, own inputs.
  wizard_pool_button <- function(what) {
    req(kitten())
    id <- wizard_actor_name()
    p <- game()$party[[id]]
    req(p)
    if (what == 'spend') {
      req(p$heart > 0)
      change(
        id,
        function(p) {
          p$heart <- p$heart - 1L
          p
        },
        paste(id, 'spends Furr-endship')
      )
    } else {
      change(
        id,
        function(p) {
          p$heart <- min(p$maxheart, p$heart + 1L)
          p
        },
        paste(id, 'recovers Furr-endship')
      )
    }
  }
  observeEvent(input$wizard_friend_gain, wizard_pool_button('gain'))
  observeEvent(input$wizard_friend_spend, wizard_pool_button('spend'))
  observeEvent(input$wizard_hug, {
    req(kitten())
    id <- input$wizard_hug_target
    giver <- wizard_actor_name()
    req(id, id != giver, game()$party[[giver]]$heart > 0)
    g <- game()
    q <- g$party[[id]]
    req(q$hp < q$maxhp)
    giver_p <- g$party[[giver]]
    giver_p$heart <- giver_p$heart - 1L
    q$hp <- q$hp + 1L
    g$party[[giver]] <- giver_p
    g$party[[id]] <- q
    game(log_event(g, paste(giver, 'hugs', id)))
  })
  observeEvent(input$wizard_reroll, {
    req(kitten())
    r <- last()
    req(r)
    i <- as.integer(input$wizard_reroll_index)
    req(i %in% seq_along(r$dice))
    x <- r$dice
    x[i] <- if (isTRUE(input$wizard_manual)) {
      wizard_manual_dice(1, 6, 'wizard_manual_reroll')
    } else {
      dice(1, 6)
    }
    z <- revise_pool(r, x, r$extra)
    last(z)
    game(log_event(
      game(),
      paste(
        if (isTRUE(input$wizard_manual)) '[physical dice]' else '[digital dice]',
        r$actor,
        'rerolls:',
        paste(x, collapse = ', '),
        'successes:',
        z$total
      )
    ))
  })
  observeEvent(input$wizard_friend_help, {
    req(kitten())
    r <- last()
    req(r, r$total < 4)
    id <- input$wizard_hug_target %||% ''
    p <- game()$party[[id]]
    req(p)
    if (p$heart < 1) {
      showNotification(paste(id, 'has no Furr-endship left.'), type = 'warning')
      return()
    }
    z <- revise_pool(r, r$dice, r$extra + 1L)
    last(z)
    change(
      id,
      function(p) {
        p$heart <- p$heart - 1L
        p
      },
      paste(id, 'adds a success for', r$actor, '— total', z$total)
    )
  })
  wizard_princess_roll <- function(field, n, sides) {
    if (isTRUE(input$wizard_manual)) {
      wizard_manual_dice(n, sides, field)
    } else {
      dice(n, sides)
    }
  }
  observeEvent(input$wizard_gift_roll, {
    p <- actor()
    req(engine()$low)
    if (p$gift < 1) {
      showNotification(paste(p$name, 'has no Gift Dice left.'), type = 'warning')
      return()
    }
    n <- whole(input$wizard_gift_n, 1, p$gift, 'Gift Dice to invoke')
    x <- wizard_princess_roll('wizard_manual_gift', n, 6)
    change(
      p$name,
      function(p) {
        p$gift <- p$gift - sum(x >= 4)
        p
      },
      paste(
        wizard_source_label(),
        p$name,
        'Gift:',
        paste(x, collapse = ', '),
        'sum',
        sum(x),
        if (anyDuplicated(x)) 'MISHAP: consult Gift table' else ''
      )
    )
  })
  observeEvent(input$wizard_picnic, {
    p <- actor()
    req(engine()$low)
    if (p$heart < 1) {
      showNotification(paste(p$name, 'has no Heart Dice left.'), type = 'warning')
      return()
    }
    n <- whole(input$wizard_heart_n, 1, p$heart, 'Heart Dice for picnic')
    x <- wizard_princess_roll('wizard_manual_picnic', n, 4)
    change(
      p$name,
      function(p) {
        p$heart <- p$heart - n
        p$hp <- min(p$maxhp, p$hp + sum(x))
        p
      },
      paste(
        wizard_source_label(),
        p$name,
        'picnic dice:',
        paste(x, collapse = ', '),
        'healing',
        sum(x)
      )
    )
  })
  observeEvent(input$wizard_help, {
    r <- last()
    req(engine()$low, !is.null(r), !r$success, identical(r$action, 'Virtue test'))
    id <- input$wizard_helper
    req(id, !id %in% c(r$actor, r$helpers))
    p <- game()$party[[id]]
    req(p, p$heart > 0)
    x <- wizard_princess_roll('wizard_manual_help', 1, 4)
    r$total <- r$total - x
    r$success <- r$total <= r$target
    r$helpers <- c(r$helpers, id)
    last(r)
    change(
      id,
      function(p) {
        p$heart <- p$heart - 1
        p
      },
      paste(
        wizard_source_label(),
        id,
        'helps',
        r$actor,
        'by',
        x,
        if (r$success) '— success!' else '— still failed'
      )
    )
  })
  start_encounter <- function(ids) {
    g <- game()
    if (!length(ids) || !all(ids %in% names(g$party))) {
      showNotification('Pick at least one character for initiative.', type = 'error')
      return()
    }
    g$order <- ids
    g$turn <- 1L
    g$round <- 1L
    game(log_event(g, 'Encounter started'))
    updateSelectInput(session, 'actor', selected = ids[1])
  }
  next_turn <- function() {
    g <- game()
    req(length(g$order))
    g$turn <- g$turn + 1L
    if (g$turn > length(g$order)) {
      g$turn <- 1L
      g$round <- g$round + 1L
    }
    game(g)
    updateSelectInput(session, 'actor', selected = g$order[g$turn])
  }
  archive_notes_button <- function() {
    g <- archive_notes(game())
    game(log_event(g, 'Notes archived'))
    updateTextAreaInput(session, 'notes', value = '')
  }
  archive_scene_button <- function() {
    g <- game()
    req(nzchar(trimws(g$scene)))
    g$scenes <- c(g$scenes, list(list(time = format(Sys.time()), text = g$scene)))
    g$scene <- ''
    game(log_event(g, 'Scene archived'))
    updateTextAreaInput(session, 'scene', value = '')
  }
  observeEvent(input$start, start_encounter(as.character(input$initiative)))
  observeEvent(input$end, {
    g <- game()
    g$order <- character()
    g$turn <- 1L
    game(log_event(g, 'Encounter ended'))
  })
  observeEvent(input$archive_scene, archive_scene_button())
  observeEvent(input$archive_notes, archive_notes_button())
  output$archived_notes <- renderText(paste(
    vapply(
      rev(game()$notes_archive),
      function(x) {
        paste(x$time, x$text, sep = '\n')
      },
      character(1)
    ),
    collapse = '\n\n'
  ))
  output$scenes <- renderText(paste(
    vapply(game()$scenes, function(x) paste(x$time, x$text, sep = '\n'), character(1)),
    collapse = '\n\n'
  ))
  observeEvent(input$next_turn, next_turn())
  output$turn <- renderText({
    g <- game()
    if (!length(g$order)) {
      'No encounter running'
    } else {
      paste('Round', g$round, '—', g$order[g$turn])
    }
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
    filename = function() paste0(gsub('[^a-zA-Z0-9_-]', '_', game()$name), '.json'),
    content = function(file) {
      jsonlite::write_json(game(), file, auto_unbox = TRUE, pretty = TRUE)
    }
  )
  load_campaign <- function(path) {
    tryCatch(
      {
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
        stopifnot(all(g$order %in% names(g$party)), g$turn >= 1, g$turn <= max(1, length(g$order)))
        for (p in g$party) {
          stopifnot(
            all(engines[[g$system]]$stats %in% names(p$stats)),
            is.numeric(p$hp),
            is.numeric(p$maxhp)
          )
        }
        sync(g)
        open_wizard()
        TRUE
      },
      error = function(e) {
        showNotification('Invalid campaign file.', type = 'error')
        FALSE
      }
    )
  }
  observeEvent(input$load, load_campaign(input$load$datapath))
  observeEvent(input$resume, {
    paths <- save_files()
    if (!length(paths)) {
      showNotification('No autosaves found yet.', type = 'warning')
      return()
    }
    if (load_campaign(paths[1])) showNotification(paste('Resumed', game()$name))
  })
}
stopifnot(identical(
  names(engines),
  c('D&D 5e', 'Perils & Princesses', 'Dungeons & Kittens')
))
shinyApp(ui, server)

library(shiny)

make_data <- function(n, confounding, within_slope, noise_sd, seed) {
  set.seed(seed)

  habitat <- factor(
    rep(c("Degraded", "Recovering", "Mature"), each = n),
    levels = c("Degraded", "Recovering", "Mature")
  )
  habitat_index <- as.numeric(habitat) - 1

  # Better habitats have both greater vegetation cover and higher baseline
  # beetle abundance. This shared habitat effect creates the confounding.
  cover_mean <- 18 + habitat_index * (22 * confounding)
  baseline <- 22 + habitat_index * (28 * confounding)
  vegetation_cover <- pmin(100, pmax(0, rnorm(3 * n, cover_mean, 7)))
  beetle_abundance <- baseline + within_slope *
    (vegetation_cover - cover_mean) + rnorm(3 * n, 0, noise_sd)

  data.frame(
    habitat = habitat,
    vegetation_cover = vegetation_cover,
    beetle_abundance = pmax(0, beetle_abundance)
  )
}

fit_line <- function(x, y) {
  coef(lm(y ~ x))[[2]]
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #f4f7f2; color: #173126; }
      .container-fluid { max-width: 1280px; padding: 22px 28px 40px; }
      .hero { background: linear-gradient(125deg, #123f34, #28785f); color: white;
              padding: 24px 28px; border-radius: 18px; margin-bottom: 20px; }
      .hero h1 { margin-top: 0; font-weight: 750; }
      .hero p { font-size: 17px; max-width: 900px; margin-bottom: 0; }
      .card { background: white; border: 1px solid #dce8df; border-radius: 15px;
              padding: 18px 20px; margin-bottom: 18px;
              box-shadow: 0 4px 16px rgba(20, 60, 45, 0.06); }
      .control-label { font-weight: 650; }
      .verdict { border-left: 7px solid #e29b3b; font-size: 17px; }
      .good { color: #17684e; font-weight: 700; }
      .reverse { color: #a34a24; font-weight: 700; }
      table { width: 100%; }
      th { color: #245c4b; }
      .small-note { color: #526a60; font-size: 13px; }
      .nav-tabs { margin: 0 0 18px; border-bottom: 2px solid #cfe0d5; }
      .nav-tabs > li > a { color: #245c4b; font-size: 16px; font-weight: 700; }
      .nav-tabs > li.active > a, .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover { color: #123f34; border: 2px solid #cfe0d5;
                                       border-bottom-color: white; }
      .model-box { background: #f7faf7; border-left: 6px solid #28785f;
                   min-height: 225px; }
      .model-formula { font-family: Georgia, serif; font-size: 21px; color: #123f34;
                       padding: 10px 12px; background: #eaf3ed; border-radius: 8px; }
      .warning-box { border-left: 7px solid #b75b35; }
      a { color: #0c6d55; }
    "))
  ),

  div(
    class = "hero",
    h1("Simpson's paradox in an ecological survey"),
    p("A pooled analysis can tell the opposite story from every habitat-specific analysis. Explore how habitat confounding can reverse the apparent relationship between vegetation cover and ground-beetle abundance.")
  ),

  tabsetPanel(
    type = "tabs",
    tabPanel(
      "1. Explore the paradox",
  fluidRow(
    column(
      width = 3,
      div(
        class = "card",
        h3("Build the survey"),
        sliderInput("confounding", "Habitat confounding strength", 0, 1.5, 1, 0.05),
        sliderInput("within_slope", "True within-habitat slope", -1.2, 0.4, -0.55, 0.05),
        sliderInput("noise_sd", "Ecological and sampling variation", 1, 18, 7, 1),
        sliderInput("n", "Sites sampled per habitat", 8, 80, 30, 2),
        numericInput("seed", "Simulation seed", 2026, min = 1, step = 1),
        actionButton("new_seed", "Generate another survey", class = "btn-success"),
        tags$hr(),
        p(class = "small-note", "The same data-generating process is used in each habitat. The habitat-specific intercepts and typical vegetation cover change together as confounding increases.")
      )
    ),
    column(
      width = 9,
      div(class = "card", plotOutput("paradox_plot", height = "520px")),
      div(
        class = "card verdict",
        h3("What would the two analyses conclude?"),
        uiOutput("verdict")
      )
    )
  ),

  fluidRow(
    column(
      width = 6,
      div(
        class = "card",
        h3("Estimated slopes"),
        tableOutput("slope_table"),
        p(class = "small-note", "Slopes are changes in expected beetle abundance for a one-percentage-point increase in vegetation cover.")
      )
    ),
    column(
      width = 6,
      div(
        class = "card",
        h3("Why does the reversal happen?"),
        tags$ol(
          tags$li("Mature habitats tend to have greater vegetation cover."),
          tags$li("They also support more beetles for reasons not represented by vegetation cover alone."),
          tags$li("Pooling habitats mistakes these between-habitat differences for a within-habitat effect."),
          tags$li("Including habitat, or analysing the scientifically relevant within-habitat contrast, separates the two sources of variation.")
        ),
        p(strong("Ecological lesson: "), "the observational unit, grouping structure and causal question must be decided before interpreting a regression coefficient.")
      )
    )
  ),

  div(
    class = "card",
    h3("Suggested classroom investigation"),
    tags$ul(
      tags$li("Set confounding to zero. Do the pooled and habitat-specific slopes still disagree?"),
      tags$li("Increase sampling variation or reduce the number of sites. How stable are the estimates?"),
      tags$li("Make the true within-habitat slope positive. Can Simpson's paradox occur in the opposite direction?"),
      tags$li("Explain which coefficient answers a within-habitat ecological question and why." )
    ),
    p(class = "small-note", "All observations are simulated in your browser. No data are uploaded or retained.")
  )
    ),

    tabPanel(
      "2. Why habitat is a confounder",
      fluidRow(
        column(
          width = 6,
          div(
            class = "card model-box",
            h3("Model 1: habitat is ignored"),
            div(class = "model-formula",
                HTML("E(Beetles<sub>i</sub>) = &beta;<sub>0</sub> + &beta;<sub>1</sub> Cover<sub>i</sub>")),
            tags$pre("lm(beetle_abundance ~ vegetation_cover, data = survey)"),
            p("This pooled model asks whether sites with more vegetation cover tend to have more beetles, without distinguishing comparisons within habitats from differences among habitats."),
            p(strong("Problem: "), "the cover coefficient can absorb habitat differences that have not been represented in the model.")
          )
        ),
        column(
          width = 6,
          div(
            class = "card model-box",
            h3("Model 2: habitat is included"),
            div(class = "model-formula",
                HTML("E(Beetles<sub>i</sub>) = &beta;<sub>0</sub> + &beta;<sub>1</sub> Cover<sub>i</sub> + &gamma;<sub>h[i]</sub>")),
            tags$pre("lm(beetle_abundance ~ vegetation_cover + habitat, data = survey)"),
            p("This adjusted model compares sites differing in vegetation cover while holding habitat type constant. Habitat-specific intercepts represent baseline differences among habitats."),
            p(strong("Interpretation: "), "the cover coefficient is the estimated within-habitat relationship, assumed here to have the same slope in all three habitats.")
          )
        )
      ),
      div(class = "card", plotOutput("model_comparison_plot", height = "430px")),
      fluidRow(
        column(
          width = 6,
          div(
            class = "card",
            h3("What changes when habitat enters the model?"),
            tableOutput("model_comparison_table"),
            p(class = "small-note", "The vegetation-cover estimate is the quantity to compare. A marked change after adding habitat is evidence that the pooled association was confounded.")
          )
        ),
        column(
          width = 6,
          div(
            class = "card warning-box",
            h3("Why call habitat a confounder?"),
            tags$ul(
              tags$li("Habitat is associated with the explanatory variable: mature habitats tend to have greater vegetation cover."),
              tags$li("Habitat also affects beetle abundance through ecological processes other than vegetation cover."),
              tags$li("Habitat is not caused by the measured vegetation cover in this simulated ecological setting."),
              tags$li("If habitat is omitted, its effect is partly attributed to vegetation cover, potentially reversing the estimated relationship.")
            ),
            uiOutput("confounding_summary")
          )
        )
      ),
      div(
        class = "card",
        h3("The ecological conclusion depends on the question"),
        p(strong("Pooled question: "), "Across all sampled sites, do sites with more cover also have more beetles? This is a descriptive association, but it mixes two sources of variation."),
        p(strong("Adjusted question: "), "Among sites in the same habitat type, how does expected beetle abundance change with vegetation cover? This is the relevant coefficient when habitat is the confounder we need to control."),
        p("Adding habitat does not automatically prove a causal effect of vegetation cover. Other unmeasured confounders, measurement error and model assumptions still matter.")
      )
    )
  )
)

server <- function(input, output, session) {
  current_seed <- reactiveVal(2026)

  observeEvent(input$seed, {
    current_seed(as.integer(input$seed))
  }, ignoreInit = FALSE)

  observeEvent(input$new_seed, {
    new_value <- sample.int(999999, 1)
    current_seed(new_value)
    updateNumericInput(session, "seed", value = new_value)
  })

  survey <- reactive({
    make_data(
      n = input$n,
      confounding = input$confounding,
      within_slope = input$within_slope,
      noise_sd = input$noise_sd,
      seed = current_seed()
    )
  })

  slopes <- reactive({
    dat <- survey()
    pooled <- fit_line(dat$vegetation_cover, dat$beetle_abundance)
    adjusted <- coef(lm(beetle_abundance ~ vegetation_cover + habitat, data = dat))[[2]]
    by_habitat <- vapply(
      split(dat, dat$habitat),
      function(z) fit_line(z$vegetation_cover, z$beetle_abundance),
      numeric(1)
    )
    list(pooled = pooled, adjusted = adjusted, by_habitat = by_habitat)
  })

  output$paradox_plot <- renderPlot({
    dat <- survey()
    cols <- c("#c05a36", "#d2a72c", "#1c7a61")

    plot(
      dat$vegetation_cover,
      dat$beetle_abundance,
      col = adjustcolor(cols[dat$habitat], alpha.f = 0.62),
      pch = 19,
      cex = 1.05,
      xlab = "Vegetation cover (%)",
      ylab = "Ground-beetle abundance",
      main = "Pooled pattern versus within-habitat patterns",
      bty = "l"
    )

    pooled_fit <- lm(beetle_abundance ~ vegetation_cover, data = dat)
    abline(pooled_fit, col = "#17262d", lwd = 4, lty = 1)

    for (i in seq_along(levels(dat$habitat))) {
      z <- dat[dat$habitat == levels(dat$habitat)[i], ]
      abline(lm(beetle_abundance ~ vegetation_cover, data = z),
             col = cols[i], lwd = 3, lty = 2)
    }

    legend(
      "topleft",
      legend = c("Pooled regression", paste(levels(dat$habitat), "habitat")),
      col = c("#17262d", cols),
      lwd = c(4, 3, 3, 3),
      lty = c(1, 2, 2, 2),
      bty = "n",
      cex = 0.9
    )
  })

  output$slope_table <- renderTable({
    s <- slopes()
    data.frame(
      Analysis = c(
        "Pooled: habitat ignored",
        "Adjusted: habitat included",
        paste(names(s$by_habitat), "habitat only")
      ),
      `Estimated slope` = round(c(s$pooled, s$adjusted, s$by_habitat), 3),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s")

  output$model_comparison_plot <- renderPlot({
    dat <- survey()
    cols <- c("#c05a36", "#d2a72c", "#1c7a61")
    pooled_fit <- lm(beetle_abundance ~ vegetation_cover, data = dat)
    adjusted_fit <- lm(beetle_abundance ~ vegetation_cover + habitat, data = dat)
    x_grid <- seq(min(dat$vegetation_cover), max(dat$vegetation_cover), length.out = 150)

    old_par <- par(mfrow = c(1, 2), mar = c(4.3, 4.4, 3.2, 1))
    on.exit(par(old_par), add = TRUE)

    plot(dat$vegetation_cover, dat$beetle_abundance,
         col = adjustcolor(cols[dat$habitat], alpha.f = 0.48), pch = 19,
         xlab = "Vegetation cover (%)", ylab = "Ground-beetle abundance",
         main = "Habitat ignored", bty = "l")
    lines(x_grid, predict(pooled_fit,
                          newdata = data.frame(vegetation_cover = x_grid)),
          col = "#17262d", lwd = 4)
    mtext("One pooled line", side = 3, line = 0.15, cex = 0.85, col = "#526a60")

    plot(dat$vegetation_cover, dat$beetle_abundance,
         col = adjustcolor(cols[dat$habitat], alpha.f = 0.48), pch = 19,
         xlab = "Vegetation cover (%)", ylab = "Ground-beetle abundance",
         main = "Habitat included", bty = "l")
    for (i in seq_along(levels(dat$habitat))) {
      new_dat <- data.frame(
        vegetation_cover = x_grid,
        habitat = factor(levels(dat$habitat)[i], levels = levels(dat$habitat))
      )
      lines(x_grid, predict(adjusted_fit, newdata = new_dat),
            col = cols[i], lwd = 3)
    }
    legend("topleft", legend = levels(dat$habitat), col = cols,
           lwd = 3, bty = "n", cex = 0.85)
    mtext("Habitat-specific intercepts; common cover slope", side = 3,
          line = 0.15, cex = 0.85, col = "#526a60")
  })

  output$model_comparison_table <- renderTable({
    dat <- survey()
    pooled_fit <- lm(beetle_abundance ~ vegetation_cover, data = dat)
    adjusted_fit <- lm(beetle_abundance ~ vegetation_cover + habitat, data = dat)
    pooled_est <- coef(pooled_fit)[["vegetation_cover"]]
    adjusted_est <- coef(adjusted_fit)[["vegetation_cover"]]
    data.frame(
      Model = c("Habitat ignored", "Habitat included"),
      Formula = c("Beetles ~ Cover", "Beetles ~ Cover + Habitat"),
      `Estimated cover slope` = round(c(pooled_est, adjusted_est), 3),
      `Meaning of cover slope` = c("Pooled association", "Within-habitat association"),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s")

  output$confounding_summary <- renderUI({
    dat <- survey()
    pooled_est <- coef(lm(beetle_abundance ~ vegetation_cover, data = dat))[["vegetation_cover"]]
    adjusted_est <- coef(lm(beetle_abundance ~ vegetation_cover + habitat, data = dat))[["vegetation_cover"]]
    change <- adjusted_est - pooled_est
    tagList(
      p(strong("For the current survey: "), sprintf(
        "adding habitat changes the estimated cover slope from %.2f to %.2f (a change of %+.2f).",
        pooled_est, adjusted_est, change
      )),
      if (sign(pooled_est) != sign(adjusted_est))
        p(class = "reverse", "The sign reverses: this is Simpson's paradox.")
      else
        p(class = "good", "The sign does not reverse with these settings, although confounding may still change the magnitude.")
    )
  })

  output$verdict <- renderUI({
    s <- slopes()
    reversal <- sign(s$pooled) != sign(s$adjusted) &&
      abs(s$pooled) > 0.02 && abs(s$adjusted) > 0.02

    if (reversal) {
      tagList(
        p(class = "reverse", "A Simpson's paradox reversal is present."),
        p(sprintf(
          "Ignoring habitat gives a pooled slope of %.2f, whereas comparing sites at the same habitat level gives an adjusted slope of %.2f.",
          s$pooled, s$adjusted
        )),
        p("The pooled coefficient combines within-habitat and between-habitat variation, so it does not answer the same ecological question as the adjusted coefficient.")
      )
    } else {
      tagList(
        p(class = "good", "No clear sign reversal occurs with these settings."),
        p(sprintf(
          "The pooled slope is %.2f and the habitat-adjusted slope is %.2f. Change the confounding strength, noise or true slope to explore when a reversal emerges.",
          s$pooled, s$adjusted
        ))
      )
    }
  })
}

shinyApp(ui, server)

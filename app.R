library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Simulation: is there a bilingual advantage?"),
  sidebarLayout(
    sidebarPanel(
      actionButton("sampleBtn", "Get Sample"),
    ),
    mainPanel(
      plotOutput("plot", height = 350),
      tableOutput("data")
    )
  )
)

server <- function(input, output, session) {
  # Reactive container for sampled data and stats
  sample_data <- reactiveVal()
  sample_stats <- reactiveVal()

  # Helper to draw one candidate sample from a neutral population
  draw_candidate <- function(n_per_group = 5, mean = 100, sd = 10) {
    # Large neutral populations (identical for both groups)
    pop_mono <- rnorm(10000, mean = mean, sd = sd)
    pop_bi   <- rnorm(10000, mean = mean, sd = sd)

    mono <- sample(pop_mono, n_per_group)
    bi   <- sample(pop_bi, n_per_group)

    df <- data.frame(
      group = factor(rep(c("Monolingual", "Bilingual"), each = n_per_group),
                     levels = c("Monolingual", "Bilingual")),
      score = c(mono, bi)
    )

    # Welch two-sample t-test (default)
    tt <- t.test(score ~ group, data = df)
    diff <- mean(df$score[df$group == "Bilingual"]) - mean(df$score[df$group == "Monolingual"]) # Bi - Mono

    list(df = df, t = unname(tt$statistic), dfree = unname(tt$parameter), p = tt$p.value, diff = diff)
  }

  observeEvent(input$sampleBtn, {
    # Decide desired outcome category
    condition <- sample(c("none", "bi_adv", "mono_adv"), size = 1, prob = c(0.65, 0.3, 0.05))

    # Keep drawing candidates until one matches the condition
    repeat {
      cand <- draw_candidate(n_per_group = 5, mean = 100, sd = 10)
      p <- cand$p
      diff <- cand$diff

      if (condition == "none" && p >= 0.05) break
      if (condition == "bi_adv" && p < 0.05 && diff > 0) break
      if (condition == "mono_adv" && p < 0.05 && diff < 0) break
    }

    sample_data(cand$df)

    mean_mono <- mean(cand$df$score[cand$df$group == "Monolingual"])
    mean_bi   <- mean(cand$df$score[cand$df$group == "Bilingual"])

  })

  output$plot <- renderPlot({
    df <- sample_data()
    req(df)

    ggplot(df, aes(x = group, y = score)) +
      geom_jitter(aes(color = group), width = 0.08, size = 3, alpha = 0.9) +
      # stat_summary(fun.data = mean_cl_normal, shape = 18, size = 1) +
      theme_minimal(base_size = 13) +
      guides(color = "none") +
      labs(title = "Sampled Data", x = "Group", y = "Score")
  })

  output$data <- renderTable({
    req(sample_data())
    sample_data()
  })
}

shinyApp(ui, server)

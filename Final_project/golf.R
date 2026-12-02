# Birdie Maker or Bogey Avoider?
# DS 400 Final Project - Bayesian Shiny app (presentation version)
#
# Model (Bayesian binomial logistic regression):
#   top10s ~ Binomial(starts, p)
#   logit(p) = beta0 + beta_birdie * z_birdie + beta_bogey * z_bogey

library(shiny)
library(tidyverse)
library(rstanarm)

## ---- Data ----
season <- read.csv("~/Documents/DS-400/data/season_2025.csv") |>
  mutate(z_birdie = as.numeric(scale(birdie_rate)),
         z_bogey  = as.numeric(scale(bogey_rate)))

b_mean <- mean(season$birdie_rate); b_sd <- sd(season$birdie_rate)
g_mean <- mean(season$bogey_rate);  g_sd <- sd(season$bogey_rate)
b_min <- floor(min(season$birdie_rate) * 100); b_max <- ceiling(max(season$birdie_rate) * 100)
g_min <- floor(min(season$bogey_rate) * 100);  g_max <- ceiling(max(season$bogey_rate) * 100)

## ---- Fit the model once when the app starts ----
model <- stan_glm(
  cbind(top10s, starts - top10s) ~ z_birdie + z_bogey,
  data = season, family = binomial,
  prior_intercept = normal(-2.6, 1),                 # ~7% top-10 rate per start
  prior = normal(0, 1, autoscale = FALSE),           # neutral: no favorite skill
  chains = 4, iter = 2000, seed = 400, refresh = 0
)
post <- as.data.frame(model)

p_more  <- mean(post$z_birdie + post$z_bogey > 0)    # P(birdies matter more | data)
or_bird <- exp(median(post$z_birdie))
or_bog  <- exp(-median(post$z_bogey))

box_css <- tags$head(tags$style(HTML("
  .result { background: #f2f8f0; border-left: 4px solid #55A868; border-radius: 4px;
            padding: 10px 16px; margin: 10px 0; font-size: 1.1em; }
  .note   { background: #f7f2fb; border-left: 4px solid #8B5CF6; border-radius: 4px;
            padding: 10px 16px; margin: 10px 0; }
")))

## ---- UI ----
ui <- navbarPage(
  title = "Birdie Maker or Bogey Avoider?",
  header = box_css,
  
  tabPanel(
    "1. The Result",
    fluidPage(
      div(class = "result",
          sprintf("Being 1 SD better at making birdies multiplies the odds of a top 10 by %.2f. ",
                  or_bird),
          sprintf("Being 1 SD better at avoiding bogeys multiplies them by %.2f. ", or_bog),
      ),
      plotOutput("effectsPlot", height = "320px"),
      div(class = "note",
          "Each curve is the posterior distribution for one skill. All of the data ",
          "is from the 2025 PGA Tour season. The x-axis shows how much being 1 SD ",
          "better at that skill changes the odds of a top-10 finish: 0% means no change, ",
          "+50% means the odds are 1.5 times higher. The further right a curve sits, ",
          "the more that skill helps. When the curves overlap there is no ",
          "clear better option."
      )
    )
  ),
  
  tabPanel(
    "2. Predict a Player",
    sidebarLayout(
      sidebarPanel(
        sliderInput("birdie", "Birdie rate (% of holes)",
                    b_min, b_max, round(b_mean * 100, 1), step = 0.1),
        sliderInput("bogey", "Bogey rate (% of holes)",
                    g_min, g_max, round(g_mean * 100, 1), step = 0.1),
        sliderInput("starts", "Events played", 5, 35, 20, step = 1),
        p(strong("Presets:")),
        actionButton("preset_aggr", "Birdie maker"),
        actionButton("preset_steady", "Grinder"),
        actionButton("preset_avg", "Tour average"),
        helpText("Birdie maker: more birdies AND more bogeys. Grinder: fewer of both.")
      ),
      mainPanel(
        uiOutput("predictionText"),
        plotOutput("predPlot", height = "280px"),
        plotOutput("scatterPlot", height = "280px")
      )
    )
  )
)

## ---- Server ----
server <- function(input, output, session) {
  
  output$effectsPlot <- renderPlot({
    # exp() turns log-odds into an odds ratio; minus 1 gives the % change in odds
    tibble(`1 SD more birdies` = exp(post$z_birdie) - 1,
           `1 SD fewer bogeys` = exp(-post$z_bogey) - 1) |>
      pivot_longer(everything(), names_to = "skill", values_to = "effect") |>
      ggplot(aes(x = effect, fill = skill)) +
      geom_density(alpha = 0.6, color = NA) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
      scale_x_continuous(labels = scales::label_percent(style_positive = "plus")) +
      scale_fill_manual(values = c("1 SD more birdies" = "#1f4e79",
                                   "1 SD fewer bogeys" = "#DD8452")) +
      labs(x = "Change in the odds of a top-10 finish (0% = no effect)", y = NULL, fill = NULL,
           title = "Which skill is more linked to top-10 finishes?") +
      theme_minimal(base_size = 15) +
      theme(legend.position = "top", axis.text.y = element_blank())
  })
  
  set_player <- function(b, g) {
    updateSliderInput(session, "birdie", value = round(min(max(b * 100, b_min), b_max), 1))
    updateSliderInput(session, "bogey",  value = round(min(max(g * 100, g_min), g_max), 1))
  }
  observeEvent(input$preset_aggr,   set_player(b_mean + b_sd, g_mean + g_sd))
  observeEvent(input$preset_steady, set_player(b_mean - b_sd, g_mean - g_sd))
  observeEvent(input$preset_avg,    set_player(b_mean, g_mean))
  
  pred <- reactive({
    zb <- (input$birdie / 100 - b_mean) / b_sd
    zg <- (input$bogey  / 100 - g_mean) / g_sd
    p     <- plogis(post$`(Intercept)` + post$z_birdie * zb + post$z_bogey * zg)
    p_avg <- plogis(post$`(Intercept)`)
    tibble(player = input$starts * p, average = input$starts * p_avg)
  })
  
  output$predictionText <- renderUI({
    d  <- pred()
    ci <- quantile(d$player, c(0.025, 0.975))
    div(class = "result",
        sprintf("Expected top-10s in %d starts: %.1f (95%% credible interval %.1f to %.1f), ",
                input$starts, mean(d$player), ci[1], ci[2]),
        sprintf("vs. %.1f for a tour-average player.", mean(d$average)))
  })
  
  output$predPlot <- renderPlot({
    pred() |>
      rename(`Your player` = player, `Tour average` = average) |>
      pivot_longer(everything(), names_to = "who", values_to = "top10s") |>
      ggplot(aes(x = top10s, fill = who)) +
      geom_density(alpha = 0.6, color = NA) +
      scale_fill_manual(values = c("Your player" = "#1f4e79", "Tour average" = "grey70")) +
      labs(x = "Expected top-10 finishes", y = NULL, fill = NULL,
           title = "Posterior: expected top-10s") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top", axis.text.y = element_blank())
  })
  
  output$scatterPlot <- renderPlot({
    ggplot(season, aes(x = birdie_rate * 100, y = bogey_rate * 100)) +
      geom_point(aes(size = top10s), color = "grey60", alpha = 0.6) +
      annotate("point", x = input$birdie, y = input$bogey, color = "#b2182b", size = 5) +
      labs(x = "Birdie rate (%)", y = "Bogey rate (%)", size = "Top-10s",
           title = "Your player (red) among real 2025 PGA Tour players") +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)

shinymle <- function() {
  ui <- shiny::fluidPage(
    theme = bslib::bs_theme(bootswatch = "darkly"),
    shiny::titlePanel("MLE Demonstrations"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::selectInput("dist", "Choose distribution:",
                           choices = c("Normal", "Exponential", "Poisson", "Binomial", "Gamma")),
        shiny::numericInput("n", "Sample size:", value = 200, min = 5),
        shiny::hr(),
        shiny::conditionalPanel("input.dist == 'Normal'",
                                shiny::numericInput("norm_mean", "True mean:", 0),
                                shiny::numericInput("norm_sd", "True sd:", 1, min = 1e-6)),
        shiny::conditionalPanel("input.dist == 'Exponential'",
                                shiny::numericInput("exp_rate", "True rate:", 1, min = 1e-6)),
        shiny::conditionalPanel("input.dist == 'Poisson'",
                                shiny::numericInput("pois_lambda", "True lambda:", 2, min = 0)),
        shiny::conditionalPanel("input.dist == 'Binomial'",
                                shiny::numericInput("binom_size", "Trials (m):", 10, min = 1),
                                shiny::numericInput("binom_p", "True p:", 0.3, min = 0, max = 1, step = 0.01)),
        shiny::conditionalPanel("input.dist == 'Gamma'",
                                shiny::numericInput("gamma_shape", "True shape:", 2, min = 1e-6),
                                shiny::numericInput("gamma_rate", "True rate:", 1, min = 1e-6)),
        shiny::actionButton("sim", "Simulate data", class = "btn-primary"),
        shiny::hr(),
        shiny::fileInput("file", "Upload CSV", accept = c(".csv")),
        shiny::checkboxInput("use_upload", "Use uploaded data", value = FALSE),
        shiny::hr(),
        shiny::radioButtons("method", "Method:", choices = c("fitdistr", "optim"), inline = TRUE),
        shiny::actionButton("estimate", "Run MLE", class = "btn-success"),
        width = 3
      ),
      shiny::mainPanel(
        shiny::tabsetPanel(
          shiny::tabPanel("Data", shiny::plotOutput("dataPlot"), shiny::verbatimTextOutput("dataSummary")),
          shiny::tabPanel("Results", shiny::verbatimTextOutput("estText")),
          shiny::tabPanel("Log-Likelihood", shiny::plotOutput("llPlot", height = "600px"))
        )
      )
    )
  )

  server <- function(input, output, session) {
    data_reactive <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$sim, {
      data_reactive(switch(input$dist,
        "Normal" = stats::rnorm(input$n, input$norm_mean, input$norm_sd),
        "Exponential" = stats::rexp(input$n, input$exp_rate),
        "Poisson" = stats::rpois(input$n, input$pois_lambda),
        "Binomial" = stats::rbinom(input$n, input$binom_size, input$binom_p),
        "Gamma" = stats::rgamma(input$n, input$gamma_shape, input$gamma_rate)
      ))
    })

    shiny::observeEvent(input$file, {
      shiny::req(input$file)
      df <- tryCatch(read.csv(input$file$datapath, header = TRUE), error = function(e) NULL)
      df <- if (is.null(df)) tryCatch(read.csv(input$file$datapath, header = FALSE), error = function(e) NULL) else df
      
      if (!is.null(df)) {
        nums <- sapply(df, is.numeric)
        if (any(nums)) data_reactive(df[[which(nums)[1]]]) else shiny::showNotification("No numeric column", type = "error")
      } else {
        shiny::showNotification("Read error", type = "error")
      }
    })

    get_data <- shiny::reactive({
      if (input$use_upload) return(shiny::req(data_reactive()))
      d <- data_reactive()
      if (is.null(d)) {
        d <- switch(input$dist,
          "Normal" = stats::rnorm(input$n, input$norm_mean, input$norm_sd),
          "Exponential" = stats::rexp(input$n, input$exp_rate),
          "Poisson" = stats::rpois(input$n, input$pois_lambda),
          "Binomial" = stats::rbinom(input$n, input$binom_size, input$binom_p),
          "Gamma" = stats::rgamma(input$n, input$gamma_shape, input$gamma_rate)
        )
      }
      d
    })

    output$dataPlot <- shiny::renderPlot({
      d <- shiny::req(get_data())
      is_discrete <- input$dist %in% c("Poisson", "Binomial")
      
      if (is_discrete) {
        df <- as.data.frame(table(d))
        ggplot2::ggplot(df, ggplot2::aes(x = as.numeric(as.character(d)), y = Freq)) +
          ggplot2::geom_col(fill = "#375a7f") +
          ggplot2::labs(title = "Count Data", x = "Value", y = "Frequency") +
          bslib::theme_bootswatch("darkly")
      } else {
        ggplot2::ggplot(data.frame(x = d), ggplot2::aes(x)) +
          ggplot2::geom_histogram(ggplot2::aes(y = ..density..), bins = 30, fill = "#375a7f", color = "white") +
          ggplot2::geom_density(color = "#00bc8c", size = 1) +
          ggplot2::labs(title = "Histogram & Density") +
          bslib::theme_bootswatch("darkly")
      }
    })

    output$dataSummary <- shiny::renderPrint({ summary(shiny::req(get_data())) })

    mle_result <- shiny::eventReactive(input$estimate, {
      d <- shiny::req(get_data())
      dist <- input$dist
      method <- input$method
      res <- list(data = d, dist = dist, method = method)

      if (method == "fitdistr") {
        if (dist == "Binomial") {
          m <- input$binom_size
          p_hat <- mean(d) / m
          res$est <- c(p = p_hat)
          res$sd <- c(p = sqrt(p_hat * (1 - p_hat) / (length(d) * m)))
          res$loglik <- sum(stats::dbinom(d, m, p_hat, log = TRUE))
          res$method <- "analytic"
        } else if (dist == "Gamma") {
          fit <- fitdistrplus::fitdist(d, "gamma", method = "mle")
          res$est <- fit$estimate
          res$sd <- fit$sd
          res$loglik <- fit$loglik
        } else {
          fit <- MASS::fitdistr(d, tolower(dist))
          res$est <- fit$estimate
          res$sd <- sqrt(diag(fit$vcov))
          res$loglik <- fit$loglik
        }
      } else {
        nll <- switch(dist,
          "Normal" = function(p) if (p[2] <= 0) 1e12 else -sum(stats::dnorm(d, p[1], p[2], log = TRUE)),
          "Exponential" = function(p) if (p[1] <= 0) 1e12 else -sum(stats::dexp(d, p[1], log = TRUE)),
          "Poisson" = function(p) if (p[1] <= 0) 1e12 else -sum(stats::dpois(d, p[1], log = TRUE)),
          "Binomial" = function(p) if (p[1] <= 0 || p[1] >= 1) 1e12 else -sum(stats::dbinom(d, input$binom_size, p[1], log = TRUE)),
          "Gamma" = function(p) if (p[1] <= 0 || p[2] <= 0) 1e12 else -sum(stats::dgamma(d, p[1], p[2], log = TRUE))
        )
        
        init <- switch(dist,
          "Normal" = c(mean(d), stats::sd(d)),
          "Exponential" = c(1 / mean(d)),
          "Poisson" = c(mean(d)),
          "Binomial" = c(mean(d) / input$binom_size),
          "Gamma" = c(mean(d)^2 / stats::var(d), mean(d) / stats::var(d))
        )
        
        fit <- stats::optim(init, nll, method = "L-BFGS-B", lower = rep(1e-8, length(init)), upper = if(dist=="Binomial") 1-1e-8 else Inf)
        res$est <- fit$par
        res$loglik <- -fit$value
        names(res$est) <- switch(dist, "Normal" = c("mean", "sd"), "Exponential" = "rate", "Poisson" = "lambda", "Binomial" = "p", "Gamma" = c("shape", "rate"))
      }
      res
    })

    output$estText <- shiny::renderPrint({
      res <- shiny::req(mle_result())
      cat("Dist:", res$dist, "| Method:", res$method, "\nLog-Lik:", round(res$loglik, 4), "\n\nEstimates:\n")
      print(res$est)
      if (!is.null(res$sd)) { cat("\nStd. Errors:\n"); print(res$sd) }
    })

    output$llPlot <- shiny::renderPlot({
      res <- shiny::req(mle_result())
      if (!res$dist %in% c("Normal", "Gamma")) return(NULL)
      
      d <- res$data
      est <- res$est
      grid_n <- 80
      
      grid <- if (res$dist == "Normal") {
        expand.grid(p1 = seq(est[1] - 2 * est[2], est[1] + 2 * est[2], length = grid_n),
                    p2 = seq(max(est[2] / 5, 1e-3), est[2] * 2, length = grid_n))
      } else {
        expand.grid(p1 = seq(max(est[1] * 0.2, 1e-3), est[1] * 3, length = grid_n),
                    p2 = seq(max(est[2] * 0.2, 1e-3), est[2] * 3, length = grid_n))
      }
      
      ll_func <- if (res$dist == "Normal") function(m, s) sum(stats::dnorm(d, m, s, log = TRUE)) else function(a, b) sum(stats::dgamma(d, a, b, log = TRUE))
      grid$ll <- mapply(ll_func, grid$p1, grid$p2)
      
      lbls <- if (res$dist == "Normal") c("Mean", "SD") else c("Shape", "Rate")
      
      ggplot2::ggplot(grid, ggplot2::aes(x = p1, y = p2, z = ll)) +
        ggplot2::geom_contour_filled() +
        ggplot2::geom_point(ggplot2::aes(x = est[1], y = est[2]), color = "white", size = 3) +
        ggplot2::labs(title = paste("Log-Likelihood:", res$dist), x = lbls[1], y = lbls[2]) +
        bslib::theme_bootswatch("darkly")
    })
  }

  shiny::shinyApp(ui, server)
}
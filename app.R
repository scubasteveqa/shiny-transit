library(shiny)
library(bslib)
library(dsdp)
library(IP)
library(precondition)
library(Rcpp)
library(S7)

ui <- page_sidebar(
  title = "Package Smoke Test",
  sidebar = sidebar(
    width = 280,
    h4("Package Versions"),
    verbatimTextOutput("package_versions"),
    hr(),
    h4("IP Address Tools"),
    textInput("ip_input", "Enter an IP address:", value = "192.168.1.1"),
    actionButton("check_ip", "Analyze IP", class = "btn-primary w-100"),
    hr(),
    h4("S7 Class Demo"),
    numericInput("s7_x", "X value:", value = 3),
    numericInput("s7_y", "Y value:", value = 4),
  ),

  layout_columns(
    value_box("Packages Loaded", textOutput("pkg_count"), theme = "primary"),
    value_box("Rcpp Version", textOutput("rcpp_ver"), theme = "info"),
    value_box("S7 Version", textOutput("s7_ver"), theme = "success"),
    col_widths = c(4, 4, 4)
  ),
  layout_columns(
    card(
      card_header("IP Address Analysis"),
      verbatimTextOutput("ip_result")
    ),
    card(
      card_header("S7 Class Demo - Point Distance"),
      verbatimTextOutput("s7_result")
    ),
    col_widths = c(6, 6)
  ),
  card(
    card_header("Rcpp Inline Function Demo"),
    verbatimTextOutput("rcpp_result")
  )
)

server <- function(input, output, session) {

  pkgs <- c("dsdp", "IP", "precondition", "Rcpp", "S7")

  output$package_versions <- renderText({
    versions <- sapply(pkgs, function(pkg) {
      paste0(pkg, ": ", packageVersion(pkg))
    })
    paste(versions, collapse = "\n")
  })

  output$pkg_count <- renderText({
    loaded <- sapply(pkgs, requireNamespace, quietly = TRUE)
    paste0(sum(loaded), " / ", length(pkgs))
  })

  output$rcpp_ver <- renderText({
    as.character(packageVersion("Rcpp"))
  })

  output$s7_ver <- renderText({
    as.character(packageVersion("S7"))
  })

  # IP address analysis
  observeEvent(input$check_ip, {
    output$ip_result <- renderText({
      ip_str <- input$ip_input
      tryCatch({
        ip_obj <- IP::ip(ip_str)
        paste(
          paste0("Input: ", ip_str),
          paste0("Valid IP: ", !is.na(ip_obj)),
          paste0("Class: ", class(ip_obj)),
          paste0("Is IPv4: ", IP::is_ipv4(ip_obj)),
          paste0("Is IPv6: ", IP::is_ipv6(ip_obj)),
          sep = "\n"
        )
      }, error = function(e) {
        paste("Error parsing IP:", conditionMessage(e))
      })
    })
  })

  # S7 class demo
  Point <- S7::new_class("Point", properties = list(
    x = S7::class_numeric,
    y = S7::class_numeric
  ))

  distance <- S7::new_generic("distance", "p")
  S7::method(distance, Point) <- function(p) {
    sqrt(p@x^2 + p@y^2)
  }

  output$s7_result <- renderText({
    p <- Point(x = input$s7_x, y = input$s7_y)
    paste(
      paste0("Point(x=", p@x, ", y=", p@y, ")"),
      paste0("Distance from origin: ", round(distance(p), 4)),
      paste0("S7 class name: ", class(p)[1]),
      sep = "\n"
    )
  })

  # Rcpp demo
  output$rcpp_result <- renderText({
    Rcpp::cppFunction('
      int fibonacci(int n) {
        if (n < 2) return n;
        return fibonacci(n - 1) + fibonacci(n - 2);
      }
    ')
    fibs <- sapply(1:10, fibonacci)
    paste(
      "Fibonacci sequence (computed via Rcpp/C++):",
      paste0("  fib(1..10) = ", paste(fibs, collapse = ", ")),
      paste0("  fib(20) = ", fibonacci(20)),
      paste0("  fib(30) = ", fibonacci(30)),
      sep = "\n"
    )
  })
}

shinyApp(ui, server)

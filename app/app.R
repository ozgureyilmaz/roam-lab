# CMS • Roam Lab | Open the project in RStudio and click Run App.
library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(leaflet)
source("agent.R", local = TRUE, encoding = "UTF-8")
source("market.R", local = TRUE, encoding = "UTF-8")
# 1. Catalog and display helpers -------------------------------------------------
products <- read.csv("data/products.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
stopifnot(nrow(products) == 10, length(unique(products$region)) == 3,
          !anyDuplicated(products$id), all(products$share <= products$gb),
          all(products$initial %in% 1:5), all(products$price > 0))
tl <- function(x) paste(x, "TL")
quota <- function(x) ifelse(is.na(x), "Unknown", paste(x, "GB"))
regions <- unique(products$region)
titleBlock <- function(title, note) div(class = "intro", h1(title), p(note))
panel <- function(...) div(class = "card", ...)
primary <- function(id, label) actionButton(id, label, class = "btn-primary")
regionCard <- function(region, code) {
  d <- products[products$region == region, ]
  div(code, h3(region),
      p(nrow(d), "plans"), strong(paste("From", tl(min(d$price)))))
}

# 2. Interface and navigation ---------------------------------------------------------
ui <- dashboardPage(skin = "black", title = "Roam Lab – eSIM",
  dashboardHeader(title = span(icon("globe"), "Roam Lab"),
    tags$li(class = "dropdown", uiOutput("cartBadge"))),
  dashboardSidebar(sidebarMenu(id = "nav",
    menuItem("Home", tabName = "home", icon = icon("home")),
    menuItem("Plans", tabName = "shop", icon = icon("sim-card")),
    menuItem("Agent Lab", tabName = "lab", icon = icon("route")),
    menuItem("Shopping Cart", tabName = "cart", icon = icon("shopping-cart")),
    menuItem("Data Analysis", tabName = "analysis", icon = icon("chart-bar")),
    menuItem("Market Intelligence", tabName = "market", icon = icon("chart-line")),
    menuItem("About Us", tabName = "about", icon = icon("circle-info")),
    menuItem("Contact", tabName = "contact", icon = icon("envelope"))
  )),
  dashboardBody(
    tags$head(includeCSS("www/style.css")),
    tabItems(
      # 2a. Home
      tabItem(tabName = "home",
        div(
          div("ROAM LAB / TRAVEL eSIM"),
          h1("Find an eSIM", br(), "for your trip."),
          p("Welcome to Roam Lab. Compare data plans or ask the agent to find one that fits your trip."),
          primary("browse", "Browse plans"), actionButton("tryLab", "Try the agent →")),
        # Display each region in the same vertical list on all screens.
        h2("Where are you going?"),
        div(regionCard("Japan","JP"), regionCard("Europe","EU"), regionCard("Global","GL")),
        p(class = "note", "Demo store with fictional plans and prices. No payments or eSIM activations.")),
      # 2b. Plan selection and ratings
      tabItem(tabName = "shop",
        titleBlock("eSIM plans", "Select a row to see the plan details, add it to your cart or rate it from 1 to 5 stars."),
        panel(div(class = "scroll", DTOutput("catalog")),
          div(class = "selection", uiOutput("detail"), primary("add", "Add to Cart"),
              radioButtons("stars", "Your rating", setNames(1:5, paste0(1:5, " ★")), selected = 5, inline = TRUE),
              actionButton("rate", "Submit rating"))),
        p(class = "note", "Hotspot data is the part of your allowance you can share with other devices. Each plan starts with one rating.")),
      # 2c. Agent Lab
      tabItem(tabName = "lab",
        titleBlock("Agent Lab", "This rule-based agent finds the cheapest plan that meets all your requirements."),
        div(class = "card controls",
          selectInput("region", "Destination", regions, selectize = FALSE),
          numericInput("days", "Trip length (days)", 7, min = 1, max = 365),
          numericInput("need", "Hotspot needed (GB)", 8, min = 1, max = 1000),
          numericInput("budget", "Budget (TL)", 900, min = 1, max = 100000)),
        div(class = "split lab",
          panel(h3("How the plans compare"), div(class = "scroll", tableOutput("reasons")),
            p(class = "note", "Global plans cover Japan and Europe. Hotspot limits apply to the full plan period.")),
          panel(h3("Seller catalog"),
            checkboxInput("complete", "Publish Kumo’s 10 GB hotspot limit", FALSE, width = "100%"),
            p("Only the visibility of Kumo’s hotspot limit changes. Prices stay the same."),
            uiOutput("offer"), uiOutput("catalogLink")))),
      # 2d. Shopping cart
      tabItem(tabName = "cart",
        titleBlock("Shopping Cart", "You can add each plan once. Select a row to remove a plan."),
        panel(div(class = "scroll", DTOutput("basket")),
          div(class = "total", span("Total"), textOutput("total")),
          div(class = "actions", primary("more", "Back to plans"),
            actionButton("remove", "Remove selected"), actionButton("clear", "Clear cart"))),
        p(class = "note", "Your cart lasts for this session. No orders are placed.")),
      # 2e. Two charts and a summary
      tabItem(tabName = "analysis",
        titleBlock("Data Analysis", "Colors identify regions. Each new rating updates both charts and the summary table."),
        div(class = "legendRow", span("Japan"), span("Europe"), span("Global"), textOutput("voteCount")),
        div(class = "split",
          panel(h3("Plan price (TL)"), plotOutput("prices", height = 310)),
          panel(h3("Average rating out of 5"), plotOutput("scores", height = 310))),
        panel(h3("Catalog summary"), tableOutput("summaryTable"),
          p(class = "note", "Each plan carries equal weight in the overall average rating."))),
      tabItem(tabName = "market", marketUI()),
      # 2f. Company
      tabItem(tabName = "about",
        titleBlock("About Us", "Roam Lab is a fictional travel eSIM store based in İzmir, Türkiye."),
        div(class = "aboutIntro",
          h2("Personal AI agents could be our next shopping interface."),
          p("“I need to share 8 GB with my laptop in Japan.” To check that request, a personal agent needs the seller to publish the hotspot limit alongside the total data allowance.")),
        div(class = "split",
          panel(h3("Our mission"), p("Help travelers compare plans by price, duration and the amount of data they can share.")),
          panel(h3("Our experiment"), p("We run the same search twice to see whether publishing one missing detail changes the recommendation."))),
        primary("demo", "Open Agent Lab →")),
      # 2g. Contact
      tabItem(tabName = "contact",
        titleBlock("Contact", "Ask us about eSIM plans and hotspot limits."),
        div(class = "split",
          panel(h3("Send a message"),
            textInput("person", "Full name", width = "100%"),
            textInput("email", "Email", width = "100%"),
            textAreaInput("message", "Message", rows = 4, width = "100%"),
            primary("send", "Send"), textOutput("inbox"),
            p(class = "note", "This demo saves your message for this session only. No email is sent.")),
          panel(h3("Roam Lab • Konak, İzmir"),
            conditionalPanel("!input.offline", leafletOutput("map", height = "300px")),
            conditionalPanel("input.offline", tags$img(class = "map", src = base64enc::dataURI(file = "www/izmir.svg", mime = "image/svg+xml"), alt = "Demo office in Konak")),
            checkboxInput("offline", "Show offline map", FALSE),
            tags$a(href = "https://www.openstreetmap.org/?mlat=38.423&mlon=27.138#map=16/38.423/27.138",
                   target = "_blank", rel = "noopener", "View demo office on OpenStreetMap ↗")))
      )
    )
  )
)

# 3. Each session has its own cart, ratings and messages. -----------
server <- function(input, output, session) {
  marketServer(input, output, session)
  cart <- reactiveVal(character())
  votes <- reactiveVal(data.frame(points = products$initial, count = rep(1, nrow(products))))
  inbox <- reactiveVal(list())
  observeEvent(input$browse, updateTabItems(session, "nav", "shop"))
  observeEvent(input$more, updateTabItems(session, "nav", "shop"))
  observeEvent(input$tryLab, updateTabItems(session, "nav", "lab"))
  observeEvent(input$demo, updateTabItems(session, "nav", "lab"))

  # 4. New ratings update this table and both charts.
  catalog <- reactive({
    d <- publish(products, isTRUE(input$complete))
    v <- votes()
    d$rating <- v$points / v$count
    d
  })
  tableView <- function(data, empty = "No plans found.") {
    datatable(data, selection = "single", rownames = FALSE, class = "compact hover",
      options = list(dom = "t", paging = FALSE, order = list(), autoWidth = FALSE,
                     language = list(emptyTable = empty)))
  }
  output$catalog <- renderDT({
    d <- catalog()
    tableView(data.frame(Plan = d$name, Region = d$region, Days = d$days,
      Data = quota(d$gb), Hotspot = quota(d$share), TL = d$price,
      Rating = round(d$rating, 2), Votes = votes()$count))
  }, server = FALSE)
  selected <- reactive(input$catalog_rows_selected)
  output$detail <- renderUI({
    i <- selected()
    if (!length(i)) return(span("Select a plan to see its details."))
    tagList(strong(products$name[i]), br(), products$description[i])
  })
  observeEvent(input$rate, {
    i <- selected()
    if (!length(i)) return(showNotification("Select a plan first.", type = "warning"))
    star <- as.integer(input$stars)
    req(star %in% 1:5)
    v <- votes()
    v$points[i] <- v$points[i] + star
    v$count[i] <- v$count[i] + 1
    votes(v)
    showNotification(paste(products$name[i], "now has an average rating of", round(v$points[i] / v$count[i], 2)))
  })

  # 5. Store stable plan IDs so sorting does not affect the cart.
  addItem <- function(id) {
    if (!length(id)) return(showNotification("Select a plan first.", type = "warning"))
    if (id %in% cart()) return(showNotification("This plan is already in your cart."))
    cart(c(cart(), id))
    updateTabItems(session, "nav", "cart")
  }
  observeEvent(input$add, addItem(products$id[selected()]))
  items <- reactive(products[match(cart(), products$id), ])
  output$basket <- renderDT({
    d <- items()
    tableView(data.frame(Plan = d$name, Region = d$region, Days = d$days,
                         Data = quota(d$gb), TL = d$price), "Your cart is empty.")
  }, server = FALSE)
  output$total <- renderText(tl(sum(items()$price)))
  output$cartBadge <- renderUI(span(icon("shopping-cart"), length(cart()), if (length(cart()) == 1) "plan" else "plans", "·", tl(sum(items()$price))))
  observeEvent(input$remove, {
    i <- input$basket_rows_selected
    if (!length(i)) return(showNotification("Select a plan to remove."))
    cart(cart()[-i])
  })
  observeEvent(input$clear, cart(character()))

  # 6. Agent input and recommendations -----------------------
  decision <- reactive({
    x <- c(input$days, input$need, input$budget)
    validate(need(length(x) == 3 && all(is.finite(x)) && all(x >= 1 & x == floor(x)) &&
      all(x <= c(365, 1000, 100000)), "Use whole numbers from 1 to 365 days, 1 to 1000 GB and 1 to 100000 TL."))
    evaluate(catalog(), input$region, input$days, input$need, input$budget)
  })
  output$reasons <- renderTable({
    d <- decision()
    data.frame(Plan = d$name, Days = d$days, Data = quota(d$gb),
               Hotspot = quota(d$share), TL = d$price, Decision = d$reason)
  }, digits = 0, width = "100%", striped = TRUE)
  choice <- reactive({
    d <- decision()
    d[d$reason == "Recommended", ]
  })
  output$offer <- renderUI({
    d <- choice()
    if (!nrow(d)) return(div(class = "offer", strong("No verified plan meets your requirements.")))
    div(class = "offer", div(class = "eyebrow", "RECOMMENDATION"),
      h2(paste(d$name, "·", tl(d$price))),
      p(d$days, "days,", quota(d$share), "of hotspot data. Lowest price for your needs."),
      primary("accept", "Add to Cart"))
  })
  observeEvent(input$accept, addItem(choice()$id), ignoreInit = TRUE)
  output$catalogLink <- renderUI({
    file <- if (input$complete) "complete.json" else "missing.json"
    d <- catalog()[c("id","name","region","days","gb","share","price","description")]
    names(d)[5:7] <- c("total_gb","hotspot_gb","price_try")
    json <- jsonlite::toJSON(d, pretty = TRUE, na = "null")
    href <- base64enc::dataURI(data = charToRaw(json), mime = "application/json")
    tags$a(id="export", class="btn btn-default", href=href, download=file, icon("download"), "Download catalog (JSON)") })

  # 7. Keep plans in the same order in both charts.
  chart <- function(d, pricePlot) {
    d$name <- factor(d$name, levels = rev(products$name))
    d$value <- if (pricePlot) d$price else d$rating
    d$label <- if (pricePlot) paste0(d$price, "  (", round(d$rating, 2), "/5)") else round(d$rating, 2)
    ggplot(d, aes(x = value, y = name, fill = region)) +
      geom_col(width = 0.58) +
      geom_text(aes(label = label), hjust = -0.08, size = 3.5, color = "#1e315c") +
      scale_fill_manual(values = c(Japan = "#315be4", Europe = "#118779", Global = "#8450be")) +
      scale_x_continuous(limits = c(0, if (pricePlot) 3250 else 5.7),
                         breaks = if (pricePlot) c(0, 1000, 2000) else 0:5) +
      labs(x = NULL, y = NULL) + theme_minimal(base_size = 13) +
      theme(legend.position = "none", panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
  }
  output$prices <- renderPlot(chart(catalog(), TRUE))
  output$scores <- renderPlot(chart(catalog(), FALSE))
  output$voteCount <- renderText(paste(sum(votes()$count), "votes"))
  output$summaryTable <- renderTable({
    d <- catalog()
    row <- function(x) c(min(x), max(x), mean(x))
    m <- rbind(row(d$price), row(d$rating))
    data.frame(Metric = c("Price (TL)", "Rating (/5)"), Minimum = m[,1],
               Maximum = m[,2], Average = m[,3])
  }, digits = 2, width = "100%")

  # 8. Contact form. Messages stay in session memory.
  observeEvent(input$send, {
    person <- trimws(input$person)
    email <- trimws(input$email)
    message <- trimws(input$message)
    if (!nzchar(person) || !nzchar(message) || !grepl("^[^@[:space:]]+@[^@[:space:]]+[.][^@[:space:]]+$", email))
      return(showNotification("Enter your name, a valid email address and a message.", type = "error"))
    entry <- list(person = person, email = email, message = message)
    inbox(append(inbox(), list(entry)))
    updateTextAreaInput(session, "message", value = "")
    showModal(modalDialog(title = "Message saved", "Your message is saved for this session.",
                          easyClose = TRUE, footer = modalButton("Close")))
  })
  output$inbox <- renderText(if (length(inbox())) paste("Messages saved", length(inbox())))

  # 9. Draw the map and mark the demo office.
  output$map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = 27.138, lat = 38.423, zoom = 12) %>%
      addMarkers(lng = 27.138, lat = 38.423,
                 popup = "Roam Lab • Konak, İzmir (demo office)")
  })
}
shinyApp(ui, server)

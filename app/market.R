# The published app reads the same dated snapshot as RStudio.
market <- read.csv("data/market_clean.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
providers <- sort(unique(market$provider))
max_usd <- ceiling(max(market$price_usd))
max_gb <- ceiling(max(market$data_gb, na.rm = TRUE))
region_colors <- c(Japan = "#2564b2", Europe = "#097860", Global = "#8254ae")

marketUI <- function() {
  pair <- function(a, b) div(class = "split", plotOutput(a, height = 318), plotOutput(b, height = 318))
  tagList(
    h1("Market Intelligence"),
    p("Published offers in USD, sampled on ", paste(unique(market$observed_on), collapse = ", "),
      ". These plans are separate from the demo store. Coverage and validity vary."),
    div(class = "controls",
        selectInput("vendor", "Provider", c("All", providers), selectize = FALSE),
        selectInput("area", "Region", c("All", "Japan", "Europe", "Global"), selectize = FALSE),
        sliderInput("usd", "Price (USD)", 0, max_usd, c(0, max_usd), step = 1),
        sliderInput("gb", "Fixed data (GB)", 0, max_gb, c(0, max_gb), step = 0.5)),
    div(class = "sample", actionButton("resetMarket", "Reset filters"), textOutput("sampleSize")),
    tabsetPanel(id = "marketTab",
      tabPanel("Value", value = "value",
        pair("unitPrice", "capacity"),
        p("Only plans with a known fixed allowance enter these charts. Each point represents one offer. Overlapping offers may share a point.")),
      tabPanel("Prices", value = "prices",
        pair("spread", "frequency"),
        p("Prices cover the full plan period. Dots show individual offers. A box requires at least two prices. The histogram uses fixed $10 intervals.")),
      tabPanel("Disclosure & regions", value = "coverage",
        pair("sharing", "heat"),
        p("Unknown means the sampled evidence did not establish permission. Permission alone does not establish a numeric cap. Empty cells have no observations.")),
      tabPanel("Offers & sources", value = "sources", div(class = "scroll", DTOutput("evidence")))),
    p(class = "note", "The full GB range includes unlimited and unknown allowances. Narrowing the range keeps only known fixed allowances. Medians describe this sample."))
}

# One filter for all six charts and the evidence table.
filterOffers <- function(d, vendor, area, usd, gb) {
  if (vendor != "All") d <- d[d$provider == vendor, ]
  if (area != "All") d <- d[d$region == area, ]
  d <- d[d$price_usd >= usd[1] & d$price_usd <= usd[2], ]
  if (gb[1] > 0 || gb[2] < max_gb)
    d <- d[!is.na(d$data_gb) & !d$unlimited & d$data_gb >= gb[1] & d$data_gb <= gb[2], ]
  d
}

marketServer <- function(input, output, session) {
  observeEvent(input$resetMarket, {
    updateSelectInput(session, "vendor", selected = "All")
    updateSelectInput(session, "area", selected = "All")
    updateSliderInput(session, "usd", value = c(0, max_usd))
    updateSliderInput(session, "gb", value = c(0, max_gb))
  })
  filtered <- reactive({
    req(input$vendor, input$area, input$usd, input$gb)
    filterOffers(market, input$vendor, input$area, input$usd, input$gb)
  })
  output$sampleSize <- renderText({
    d <- filtered()
    if (!nrow(d)) return("No matching offers. Widen the filters or reset them.")
    sprintf("%d of %d offers   /   %d with a fixed quota   /   %d providers",
      nrow(d), nrow(market), sum(!is.na(d$usd_per_gb)), length(unique(d$provider)))
  })
  offers <- reactive({
    d <- filtered()
    validate(need(nrow(d) > 0, "No matching offers."))
    d
  })
  fixed <- reactive({
    d <- offers()
    d <- d[!is.na(d$usd_per_gb), ]
    validate(need(nrow(d) > 0, "No fixed quotas in this selection."))
    d
  })
  themeMarket <- theme_minimal(base_size = 12) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold", size = 13), plot.margin = margin(15,16,8,12))
  output$unitPrice <- renderPlot({
    d <- fixed()
    m <- aggregate(usd_per_gb ~ provider, d, median)
    m$n <- as.integer(table(d$provider)[m$provider])
    ggplot(m, aes(usd_per_gb, reorder(provider, -usd_per_gb))) +
      geom_col(fill = "#337ab7", width = .58) +
      geom_text(aes(label = sprintf("$%.2f  (n=%d)", usd_per_gb, n)), hjust = -.08, size = 3.4) +
      scale_x_continuous(expand = expansion(mult = c(0,.62))) +
      labs(title = "Median price per GB", x = "USD per GB", y = NULL) + themeMarket
  })
  output$capacity <- renderPlot({
    ggplot(fixed(), aes(data_gb, price_usd, color = region)) +
      geom_point(size = 3, alpha = .72) + scale_color_manual(values = region_colors) +
      labs(title = "Allowance and price", x = "Data (GB)", y = "USD", color = NULL) + themeMarket
  })
  output$spread <- renderPlot({
    d <- offers()
    many <- d[ave(d$price_usd, d$provider, FUN = length) >= 2, ]
    ggplot(d, aes(price_usd, provider)) +
      geom_boxplot(data = many, fill = "#c5dfef", outlier.shape = NA, width = .48) +
      geom_point(position = position_jitter(width = 0, height = .10, seed = 37), color = "#165783", alpha = .68) +
      labs(title = "Price spread by provider", x = "USD", y = NULL) + themeMarket
  })
  output$frequency <- renderPlot({
    ggplot(offers(), aes(price_usd)) +
      geom_histogram(binwidth = 10, boundary = 0, closed = "left", fill = "#177e74", color = "white") +
      labs(title = "Offers by price band", x = "USD", y = "Offers") + themeMarket
  })
  output$sharing <- renderPlot({
    ggplot(offers(), aes(y = provider, fill = hotspot)) +
      geom_bar(width = .6) +
      scale_fill_manual(values = c(Allowed = "#087e72", Unknown = "#65748d", Prohibited = "#bc5723")) +
      labs(title = "Hotspot policy by provider", x = "Offers", y = NULL, fill = NULL) + themeMarket
  })
  output$heat <- renderPlot({
    d <- offers()
    m <- aggregate(price_usd ~ region + provider, d, median)
    m$n <- aggregate(price_usd ~ region + provider, d, length)$price_usd
    ggplot(m, aes(region, provider, fill = price_usd)) +
      geom_tile(color = "white") +
      geom_text(aes(label = sprintf("$%.2f\nn=%d", price_usd, n)), size = 3.3) +
      scale_fill_gradient(low = "#edf5ff", high = "#64b4de", guide = "none") +
      scale_x_discrete(limits = c("Japan", "Europe", "Global")) +
      labs(title = "Median plan price (USD)", x = NULL, y = NULL) + themeMarket
  })
  output$evidence <- renderDT({
    d <- offers()
    links <- sprintf('<a href="%s" target="_blank" rel="noopener noreferrer">Source</a>',
                     htmltools::htmlEscape(d$source_url, attribute = TRUE))
    datatable(data.frame(Provider = d$provider, Region = d$region, Plan = d$plan,
      Days = d$days, GB = ifelse(d$unlimited, "Unlimited", ifelse(is.na(d$data_gb), "Unknown", d$data_gb)),
      USD = d$price_usd, Hotspot = d$hotspot, Link = links, Notes = d$notes),
      rownames = FALSE, escape = c(1:7,9), selection = "none", options = list(pageLength = 5, dom = "tip"))
  }, server = FALSE)
}

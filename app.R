library(shiny)
library(shinychat)
library(bslib)


product_file <- if (file.exists("data/products.csv")) {
  "data/products.csv"
} else {
  "data/demo_products.csv"
}
products <- read.csv(product_file, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
required_columns <- c("id", "title", "description", "category", "price", "rating", "stock")
stopifnot(all(required_columns %in% names(products)))
products$id <- as.integer(products$id)
products$price <- as.numeric(products$price)
products$stock <- as.integer(products$stock)
products$rating <- as.numeric(products$rating)
products <- products[!is.na(products$id) & !is.na(products$price) & products$price >= 0, ]


# Here is deterministic matching, not an LLM.
category_aliases <- list(
  "mobile-accessories" = c("耳机", "耳塞", "充电器", "手机配件", "headphone", "earphone", "earbud", "headset", "charger", "accessor"),
  "smartphones" = c("手机", "智能手机", "phone", "smartphone"),
  "laptops" = c("笔记本", "电脑", "手提电脑", "laptop", "notebook"),
  "kitchen-accessories" = c("厨房", "厨具", "kitchen", "cook"),
  "home-decoration" = c("家居", "装饰", "摆件", "decoration", "decor"),
  "beauty" = c("美妆", "口红", "化妆", "beauty", "makeup"),
  "sports-accessories" = c("运动", "健身", "sports", "fitness")
)

parse_category <- function(query, available_categories) {
  q <- tolower(query)
  for (cat in names(category_aliases)) {
    if (!(cat %in% available_categories)) next
    terms <- category_aliases[[cat]]
    if (any(vapply(terms, function(term) grepl(term, q, fixed = TRUE), logical(1)))) {
      return(cat)
    }
  }
  NULL
}

parse_budget <- function(query) {
  if (!grepl("预算|以内|以下|不超过|少于|under|below|budget|less than|\\$", query,
             ignore.case = TRUE, perl = TRUE)) return(NULL)
  hits <- regmatches(query, gregexpr("[0-9]+(?:\\.[0-9]+)?", query, perl = TRUE))[[1]]
  if (length(hits) == 0) return(NULL)
  value <- suppressWarnings(as.numeric(hits[1]))
  if (is.na(value) || value <= 0) return(NULL)
  value
}

# Detect which PRODUCT the user actually wants, not just its broad category.
parse_product_intent <- function(query) {
  q <- tolower(query)
  if (grepl("耳机|耳塞|耳麦|headphone|earphone|earbud|headset", q, perl = TRUE)) return("audio")
  if (grepl("充电|charger|charging|power adapter", q, perl = TRUE)) return("charging")
  if (grepl("笔记本|手提电脑|laptop|notebook", q, perl = TRUE)) return("laptop")
  if (grepl("手机|smartphone|mobile phone", q, perl = TRUE)) return("smartphone")
  NULL
}

intent_label <- function(intent) {
  switch(intent,
         audio = "Headphones / Earbuds",
         charging = "Charging accessories",
         laptop = "Laptops",
         smartphone = "Smartphones",
         "Products")
}

# Score direct matches more highly than other products in the same category.
# Matching is based on catalog title/description, with a few demo preferences.
product_scores <- function(p, intent, query = "") {
  if (is.null(intent) || !nrow(p)) return(rep(0, nrow(p)))
  pattern <- switch(intent,
                    audio = "earbuds?|headphones?|headsets?|earphones?|耳机|耳塞",
                    charging = "charg(?:e|er|ing)|adapter|充电",
                    laptop = "laptops?|notebooks?|笔记本",
                    smartphone = "smartphones?|智能手机|手机",
                    "a^" # no match
  )
  title <- tolower(ifelse(is.na(p$title), "", p$title))
  description <- tolower(ifelse(is.na(p$description), "", p$description))
  title_match <- grepl(pattern, title, perl = TRUE)
  description_match <- grepl(pattern, description, perl = TRUE)
  scores <- 100 * as.integer(title_match) + 30 * as.integer(description_match)

  # Preferences only affect ordering INSIDE the direct-match list.
  if (identical(intent, "audio")) {
    if (grepl("降噪|anc|noise.cancel", query, ignore.case = TRUE, perl = TRUE)) {
      scores <- scores + 35 * as.integer(
        title_match & grepl("active noise cancellation|\\banc\\b", paste(title, description), perl = TRUE))
    }
    if (grepl("蓝牙|无线|wireless|bluetooth", query, ignore.case = TRUE, perl = TRUE)) {
      scores <- scores + 15 * as.integer(title_match & grepl("wireless|bluetooth", paste(title, description)))
    }
    if (grepl("耳塞|入耳|earbud|in.ear", query, ignore.case = TRUE, perl = TRUE)) {
      scores <- scores + 25 * as.integer(title_match & grepl("earbud|in.ear", title, perl = TRUE))
    }
    if (grepl("头戴|headphone|over.ear", query, ignore.case = TRUE, perl = TRUE)) {
      scores <- scores + 25 * as.integer(title_match & grepl("headphone|over.ear", title, perl = TRUE))
    }
  }
  scores
}

# All product views use this ONE ranking logic.
rank_products <- function(category, budget, intent = NULL, query = "") {
  p <- products
  if (!is.null(category) && !identical(category, "All")) {
    p <- p[p$category == category, , drop = FALSE]
  }
  if (is.null(budget) || is.na(budget)) budget <- Inf
  p <- p[p$price <= budget & p$stock > 0, , drop = FALSE]
  if (!nrow(p)) return(list(primary = p, related = p))

  if (is.null(intent)) {
    p <- p[order(p$price, -p$rating), , drop = FALSE]
    return(list(primary = p, related = p[0, , drop = FALSE]))
  }

  score <- product_scores(p, intent, query)
  primary <- p[score > 0, , drop = FALSE]
  related <- p[score == 0, , drop = FALSE]
  if (nrow(primary)) {
    primary <- primary[order(-score[score > 0], primary$price, -primary$rating), , drop = FALSE]
  }
  if (nrow(related)) related <- related[order(related$price), , drop = FALSE]
  list(primary = primary, related = related)
}

money <- function(x) sprintf("Demo $%.2f", x)

ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$style(HTML("
    body { background: #f5f7fa; }
    .demo-panel { background: white; border: 1px solid #e2e8f0; border-radius: 14px;
                  padding: 18px; margin-bottom: 16px; }
    .demo-title { font-weight: 700; margin: 0 0 12px; }
    .demo-subtitle { color: #596879; }
    table { font-size: 0.9rem; }
  ")),
  div(style = "margin: 22px 0;",
      h2("Looda Agentic Commerce | Shopping + Mock Payment"),
      p(class = "demo-subtitle",
        "Stage 1 V3: add direct and related items to one cart. Products and payments are simulated; no real orders are placed."),
      tags$small(paste("Data file:", product_file))),
  fluidRow(
    column(
      5,
      div(class = "demo-panel",
          h4(class = "demo-title", "1. Shopping Chat"),
          chat_ui(
            "shop_chat",
            greeting = paste(
              "Hello! Tell me what you're looking for.",
              "For example: **推荐100以内的耳机** or **laptop under 700**."
            ),
            placeholder = "e.g. 推荐100以内的耳机",
            width = "100%", height = "520px", fill = FALSE,
            drawer = FALSE, show_history = FALSE, enable_cancel = FALSE,
            allow_attachments = FALSE
          ))
    ),
    column(
      7,
      div(class = "demo-panel",
          h4(class = "demo-title", "2. Product Search"),
          fluidRow(
            column(5, selectInput("category", "Category",
                                  choices = c("All", sort(unique(products$category))),
                                  selected = "All")),
            column(4, numericInput("budget", "Max item price (demo $)",
                                   value = 1000, min = 1, step = 10)),
            column(3, tags$div(style = "padding-top: 30px;",
                               actionButton("reset_search", "Reset filters")))
          ),
          h5("Best matches for your request"),
          tags$small(class = "demo-subtitle", textOutput("search_focus", inline = TRUE)),
          tableOutput("results"),
          
          # Main product selection
          tags$hr(),
          selectInput(
            "product_id",
            "Choose a best-match product",
            choices = NULL
          ),
          actionButton(
            "add_to_cart",
            "Add matching item to cart",
            class = "btn-primary"
          ),
          
          # Related products (displayed below main products)
          conditionalPanel(
            condition = "output.has_related",
            tags$hr(),
            h5("Explore other items in this category"),
            tags$small(
              class = "demo-subtitle",
              paste(
                "Optional same-category products",
                "(not verified accessories or compatible products)."
              )
            ),
            tableOutput("related_results"),
            selectInput(
              "related_product_id",
              "Choose an optional product",
              choices = NULL
            ),
            actionButton(
              "add_related_to_cart",
              "Add related item to cart",
              class = "btn-outline-primary"
            )
          ),
        ),
          
      div(class = "demo-panel",
          h4(class = "demo-title", "3. Shopping Cart + Mock Payment"),
          tableOutput("cart_table"),
          strong(textOutput("cart_total", inline = TRUE)),
          fluidRow(
            column(8, selectInput("cart_remove_id", "Remove a product", choices = NULL)),
            column(4, tags$div(style = "padding-top: 30px;",
                               actionButton("remove_cart_item", "Remove 1", class = "btn-outline-danger")))
          ),
          numericInput("approval_limit", "User-authorised demo payment limit",
                       value = 300, min = 1, step = 50),
          actionButton("checkout", "Review mock checkout", class = "btn-success"),
          actionButton("clear_cart", "Clear cart"),
          tags$hr(),
          strong("Last mock order: "),
          textOutput("order_info", inline = TRUE)
      )
    )
  )
)

server <- function(input, output, session) {
  cart <- reactiveVal(data.frame(
    id = integer(), title = character(), price = numeric(), qty = integer(),
    stringsAsFactors = FALSE
  ))
  last_order <- reactiveVal("None")

  search_context <- reactiveVal(list(intent = NULL, query = ""))

  ranked_products <- reactive({
    ctx <- search_context()
    rank_products(input$category, input$budget, ctx$intent, ctx$query)
  })

  filtered_products <- reactive(ranked_products()$primary)

  output$search_focus <- renderText({
    intent <- search_context()$intent
    if (is.null(intent)) "Products matching your category and budget"
    else paste0("Prioritising: ", intent_label(intent), " (then price / preferences)")
  })

  output$results <- renderTable({
    p <- head(filtered_products(), 8)
    if (nrow(p) == 0) {
      return(data.frame(Notice = "No direct matches. Try a different query or budget."))
    }
    data.frame(
      ID = p$id, Product = p$title, Category = p$category,
      `Demo price` = sprintf("$%.2f", p$price),
      Rating = sprintf("%.1f", p$rating), Stock = p$stock,
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, rownames = FALSE)

  output$related_results <- renderTable({
    p <- head(ranked_products()$related, 6)
    if (!nrow(p)) return(NULL)
    data.frame(ID = p$id, Product = p$title,
               `Demo price` = sprintf("$%.2f", p$price),
               check.names = FALSE)
  }, striped = TRUE, bordered = FALSE, rownames = FALSE)

  output$has_related <- reactive(nrow(ranked_products()$related) > 0)
  outputOptions(output, "has_related", suspendWhenHidden = FALSE)

  observeEvent(filtered_products(), {
    p <- head(filtered_products(), 100)
    choices <- stats::setNames(as.character(p$id),
                               sprintf("#%s — %s (%s)", p$id, p$title, money(p$price)))
    updateSelectInput(session, "product_id", choices = choices,
                      selected = if (length(choices)) choices[[1]] else character(0))
  }, ignoreInit = FALSE)


  observeEvent(ranked_products()$related, {
    p <- head(ranked_products()$related, 100)
    choices <- stats::setNames(as.character(p$id),
                               sprintf("#%s — %s (%s)", p$id, p$title, money(p$price)))
    updateSelectInput(session, "related_product_id", choices = choices,
                      selected = if (length(choices)) choices[[1]] else character(0))
  }, ignoreInit = FALSE)

  add_item <- function(id) {
    p <- products[products$id == id, , drop = FALSE]
    if (nrow(p) == 0 || p$stock[1] < 1) return("Product unavailable.")
    cur <- cart()
    i <- match(id, cur$id)
    if (!is.na(i)) {
      if (cur$qty[i] >= p$stock[1]) return("Cannot add: mock stock limit reached.")
      cur$qty[i] <- cur$qty[i] + 1L
    } else {
      cur <- rbind(cur, data.frame(id = id, title = p$title[1],
                                   price = p$price[1], qty = 1L))
    }
    cart(cur)
    paste0("Added **", p$title[1], "** to the demo cart (", money(p$price[1]), ").")
  }

  # Validate selectable products against the current search results.
  # This prevents stale dropdown values from adding a hidden / filtered item.
  add_selected <- function(id, group = c("primary", "related")) {
    group <- match.arg(group)
    p <- ranked_products()[[group]]
    if (is.null(id) || !length(id) || !nzchar(as.character(id[1])) ||
        !(as.integer(id[1]) %in% p$id)) {
      return("That item is no longer available in the current search. Please select it again.")
    }
    add_item(as.integer(id[1]))
  }

  notify_add <- function(reply) {
    chat_append("shop_chat", reply)
    showNotification(gsub("*", "", reply, fixed = TRUE), type = "message")
  }

  observeEvent(input$add_to_cart, {
    notify_add(add_selected(input$product_id, "primary"))
  })

  observeEvent(input$add_related_to_cart, {
    notify_add(add_selected(input$related_product_id, "related"))
  })


  match_chat_addition <- function(query) {
    q <- tolower(trimws(query))
    if (!grepl("加入|添加|放进购物车|加进购物车|\\badd\\b|\\bput\\b", q,
               ignore.case = TRUE, perl = TRUE)) return(NULL)

    group <- if (grepl("相关|配件|related|optional", q, ignore.case = TRUE, perl = TRUE))
      "related" else "primary"
    currently_visible <- rbind(ranked_products()$primary, ranked_products()$related)
    if (!nrow(currently_visible)) return("No available products match the current filters.")

    # 1. Explicit product ID
    id_hit <- regmatches(q, regexec("#\\s*([0-9]+)", q, perl = TRUE))[[1]]
    if (length(id_hit) > 1) {
      id <- as.integer(id_hit[2])
      if (!(id %in% currently_visible$id)) {
        return("Product ID is not available under the current filters.")
      }
      return(add_item(id))
    }

    # 2. Ordinal position inside PRIMARY or RELATED product list.
    ordinal <- NA_integer_
    number_hit <- regmatches(q, regexec("第\\s*([0-9]+)\\s*款", q, perl = TRUE))[[1]]
    if (length(number_hit) > 1) ordinal <- as.integer(number_hit[2])
    if (is.na(ordinal)) {
      cn_nums <- c("第一" = 1L, "第二" = 2L, "第三" = 3L, "第四" = 4L, "第五" = 5L)
      for (prefix in names(cn_nums)) {
        if (grepl(prefix, q, fixed = TRUE)) {ordinal <- cn_nums[[prefix]]; break}
      }
    }
    if (is.na(ordinal)) {
      en_nums <- c("first" = 1L, "second" = 2L, "third" = 3L)
      for (term in names(en_nums)) {
        if (grepl(term, q, fixed = TRUE)) {ordinal <- en_nums[[term]]; break}
      }
    }
    if (!is.na(ordinal)) {
      p <- ranked_products()[[group]]
      if (nrow(p) < ordinal || ordinal < 1) {
        return(if (group == "related") "No related item at that position." else "No best-match item at that position.")
      }
      return(add_item(p$id[ordinal]))
    }

    # 3. Explicit catalog title mentioned in user message.
    titles <- tolower(currently_visible$title)
    hits <- which(vapply(titles, function(t) grepl(t, q, fixed = TRUE), logical(1)))
    if (length(hits) == 1) return(add_item(currently_visible$id[hits]))

    # 4. Chinese/English keywords mapped to names in this demo catalog.
    # Apply SPECIFIC phrases before broad ones
    aliases <- list(
      list(query = "充电板|充电盘|charging pad", title = "charging pad"),
      list(query = "充电器|旅行充电器|charger", title = "charger"),
      list(query = "降噪耳机|anc headphones", title = "anc|noise cancellation"),
      list(query = "耳塞|earbuds?", title = "earbud"),
      list(query = "耳机|headphones?|headsets?", title = "earbud|headphone|headset")
    )
    for (alias in aliases) {
      if (!grepl(alias$query, q, ignore.case = TRUE, perl = TRUE)) next
      matches <- which(grepl(alias$title, titles, ignore.case = TRUE, perl = TRUE))
      if (length(matches) == 1) return(add_item(currently_visible$id[matches]))
      if (length(matches) > 1) {
        choices <- paste(sprintf("#%s %s", currently_visible$id[matches],
                                 currently_visible$title[matches]), collapse = "; ")
        return(paste0("More than one product matches. Please specify an ID: ", choices))
      }
    }
    "I could not identify the item. Try **加入 #4**, **加入充电器**, or **加入相关第一款**."
  }

  observeEvent(input$shop_chat_user_input, {
    q <- trimws(input$shop_chat_user_input)
    if (!nzchar(q)) return()

    cart_command <- match_chat_addition(q)
    if (!is.null(cart_command)) {
      chat_append("shop_chat", cart_command)
      return()
    }
    if (grepl("结账|支付|checkout|pay now", q, ignore.case = TRUE)) {
      chat_append("shop_chat",
                  "Please review the cart and click **Review mock checkout**. Payment always requires explicit confirmation.")
      return()
    }

    detected_category <- parse_category(q, unique(products$category))
    detected_budget <- parse_budget(q)
    detected_intent <- parse_product_intent(q)

    # A new product/category request replaces the old focus.
    # Budget-only follow-ups retain the previous product focus.
    old_context <- search_context()
    next_intent <- if (!is.null(detected_intent) || !is.null(detected_category)) {
      detected_intent
    } else {
      old_context$intent
    }
    next_query <- if (!is.null(detected_intent)) q else old_context$query

    new_category <- if (is.null(detected_category)) input$category else detected_category
    new_budget <- if (is.null(detected_budget)) input$budget else detected_budget
    search_context(list(intent = next_intent, query = next_query))
    if (!is.null(detected_category)) updateSelectInput(session, "category", selected = detected_category)
    if (!is.null(detected_budget)) updateNumericInput(session, "budget", value = detected_budget)

    ranking <- rank_products(new_category, new_budget, next_intent, next_query)
    p <- ranking$primary
    related <- ranking$related

    if (is.null(detected_category) && is.null(detected_budget) && is.null(detected_intent)) {
      reply <- paste(
        "Tell me the **product** and your **budget**.",
        "Try: `推荐100以内的耳机`, `降噪耳机100以内`, or `laptop under 700`.",
        "This demo uses product intent rules, not an LLM."
      )
    } else if (nrow(p) == 0) {
      reply <- paste0(
        "No exact product matched your request and budget.",
        if (nrow(related)) " Other category items are shown separately on the right." else " Try a higher budget or another product."
      )
    } else {
      top <- head(p, 3)
      lines <- sprintf("- **#%s %s** — %s (rating %.1f)",
                       top$id, top$title, money(top$price), top$rating)
      intro <- if (!is.null(next_intent)) {
        paste0("Found **", nrow(p), "** matching ", intent_label(next_intent), " products:")
      } else {
        paste0("Found **", nrow(p), "** category matches (lowest-priced first):")
      }
      reply <- paste(c(
        intro, lines,
        if (nrow(related)) {
          paste0("Other items in this category (optional; compatibility not verified):\n",
                 paste(sprintf("- **#%s %s** — %s", head(related$id, 3),
                               head(related$title, 3), money(head(related$price, 3))),
                       collapse = "\n"))
        } else NULL,
        "Add best matches with **加入第一款**, or optional items with **加入相关第一款**, **加入 #4**, or **加入充电器**. You can also use the separate selectors on the right."
      ), collapse = "\n")
    }
    chat_append("shop_chat", reply)
  })

  observeEvent(input$reset_search, {
    search_context(list(intent = NULL, query = ""))
    updateSelectInput(session, "category", selected = "All")
    updateNumericInput(session, "budget", value = 1000)
  })

  output$cart_table <- renderTable({
    x <- cart()
    if (!nrow(x)) return(data.frame(Status = "Your cart is empty."))
    data.frame(Product = x$title, Unit = sprintf("$%.2f", x$price),
               Qty = x$qty, Subtotal = sprintf("$%.2f", x$price * x$qty),
               check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)

  observeEvent(cart(), {
    p <- cart()
    choices <- stats::setNames(as.character(p$id),
                               sprintf("#%s — %s (qty %s)", p$id, p$title, p$qty))
    updateSelectInput(session, "cart_remove_id", choices = choices,
                      selected = if (length(choices)) choices[[1]] else character(0))
  }, ignoreInit = FALSE)

  observeEvent(input$remove_cart_item, {
    id <- suppressWarnings(as.integer(input$cart_remove_id))
    cur <- cart()
    if (!length(id) || is.na(id) || !(id %in% cur$id)) return()
    i <- match(id, cur$id)
    removed_title <- cur$title[i]
    cur$qty[i] <- cur$qty[i] - 1L
    cur <- cur[cur$qty > 0, , drop = FALSE]
    cart(cur)
    showNotification(paste("Removed one:", removed_title), type = "message")
  })

  cart_total <- reactive(sum(cart()$price * cart()$qty))
  output$cart_total <- renderText(paste("Cart total:", money(cart_total())))
  output$order_info <- renderText(last_order())

  observeEvent(input$clear_cart, {
    cart(cart()[0, , drop = FALSE])
  })

  observeEvent(input$checkout, {
    if (nrow(cart()) == 0) {
      showNotification("Add a product before checkout.", type = "warning")
      return()
    }
    showModal(modalDialog(
      title = "Confirm simulated checkout",
      p("Amount:", strong(money(cart_total()))),
      p("User-authorised limit:", money(input$approval_limit)),
      p("Demo only. No bank cards or real payments are involved."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("confirm_checkout", "Confirm mock payment", class = "btn-success")),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirm_checkout, {
    removeModal()
    if (!nrow(cart())) return()
    amount <- cart_total()
    if (amount > input$approval_limit) {
      reply <- paste0("**Mock payment BLOCKED**: ", money(amount),
                      " exceeds the user-authorised limit of ", money(input$approval_limit),
                      ". Please adjust the cart or explicitly change your demo limit.")
      chat_append("shop_chat", reply)
      showNotification("Mock payment blocked by user-authorised limit.", type = "error")
      return()
    }
    order_id <- paste0("DEMO-", format(Sys.time(), "%Y%m%d-%H%M%S"))
    last_order(paste(order_id, "| Approved (simulated) |", money(amount)))
    cart(cart()[0, , drop = FALSE])
    chat_append("shop_chat",
                paste0("**Simulated payment approved** for ", money(amount),
                       ". Demo order: `", order_id, "`. No real payment occurred."))
    showNotification("Mock payment approved — no funds moved.", type = "message")
  })
}

shinyApp(ui = ui, server = server)

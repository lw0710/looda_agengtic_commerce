library(shiny)
library(shinychat)
library(bslib)


product_file <- if (file.exists("data/products.csv")) {
  "data/products.csv"
} else if (file.exists("data/demo_products.csv")) {
  "data/demo_products.csv"
} else {
  stop("Missing catalog: put products.csv or demo_products.csv inside data/.")
}
products <- read.csv(product_file, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
required_columns <- c("id", "title", "description", "category", "price", "rating", "stock")
stopifnot(all(required_columns %in% names(products)))
products$id <- suppressWarnings(as.integer(products$id))
products$price <- suppressWarnings(as.numeric(products$price))
products$stock <- suppressWarnings(as.integer(products$stock))
products$rating <- suppressWarnings(as.numeric(products$rating))
products <- products[
  !is.na(products$id) & !duplicated(products$id) &
  !is.na(products$price) & products$price >= 0 &
  !is.na(products$stock) & products$stock >= 0,
  , drop = FALSE
]
products$rating[is.na(products$rating)] <- 0
if (!nrow(products)) stop("Catalog contains no valid products.")

# Partner metadata is optional; existing catalogs remain compatible.
# Only explicitly registered merchant IDs or product IDs receive priority.
if (!"merchant_id" %in% names(products)) products$merchant_id <- ""
if (!"merchant_name" %in% names(products)) products$merchant_name <- ""
products$merchant_id <- trimws(as.character(products$merchant_id))
products$merchant_name <- as.character(products$merchant_name)
products$merchant_id[is.na(products$merchant_id)] <- ""
products$merchant_name[is.na(products$merchant_name)] <- ""
if (!"brand" %in% names(products)) products$brand <- ""
products$brand <- as.character(products$brand)
products$brand[is.na(products$brand) | !nzchar(trimws(products$brand))] <- "Not specified"
products$merchant_name[!nzchar(trimws(products$merchant_name))] <- "Not specified"
partner_file <- "data/looda_partners.csv"
partners <- if (file.exists(partner_file)) {
  read.csv(partner_file, colClasses = "character", stringsAsFactors = FALSE)
} else data.frame(scope = character(), partner_id = character(), active = character())
stopifnot(all(c("scope", "partner_id", "active") %in% names(partners)))
partners <- partners[which(tolower(trimws(partners$active)) %in% c("true", "1", "yes")), , drop = FALSE]
merchant_ids <- trimws(partners$partner_id[which(partners$scope == "merchant")])
product_ids <- trimws(partners$partner_id[which(partners$scope == "product")])
products$looda_partner <- (nzchar(products$merchant_id) & products$merchant_id %in% merchant_ids) |
  as.character(products$id) %in% product_ids
partner_label <- function(p) ifelse(p$looda_partner, "Looda Partner (priority)", "")
# Explicit price preference takes precedence over commercial ranking.
price_first <- function(query) grepl("最便宜|最低价|价格从低到高|cheapest|lowest.price", query, ignore.case = TRUE, perl = TRUE)
partner_order <- function(p, score, query) {
  if (price_first(query)) return(order(p$price, -score, -p$rating, p$id))
  order(-as.integer(p$looda_partner), -score, p$price, -p$rating, p$id)
}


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
rank_products <- function(category, budget, intent = NULL, query = "", ids = NULL, include_out_of_stock = FALSE) {
  p <- products
  if (!is.null(ids)) p <- p[p$id %in% ids, , drop = FALSE]
  if (!is.null(category) && !identical(category, "All")) {
    p <- p[p$category == category, , drop = FALSE]
  }
  if (is.null(budget) || is.na(budget)) budget <- Inf
  p <- p[p$price <= budget & (include_out_of_stock | p$stock > 0), , drop = FALSE]
  if (!nrow(p)) return(list(primary = p, related = p))

  if (is.null(intent)) {
    p <- p[partner_order(p, rep(0, nrow(p)), query), , drop = FALSE]
    return(list(primary = p, related = p[0, , drop = FALSE]))
  }

  score <- product_scores(p, intent, query)
  # Explicit audio requirements must match before partner priority applies.
  eligible <- score > 0
  if (identical(intent, "audio")) {
    txt <- paste(p$title, p$description)
    if (grepl("降噪|anc|noise.cancel", query, ignore.case = TRUE)) eligible <- eligible & grepl("active noise cancellation|\\banc\\b", txt, ignore.case = TRUE, perl = TRUE)
    if (grepl("无线|蓝牙|wireless|bluetooth", query, ignore.case = TRUE)) eligible <- eligible & grepl("wireless|bluetooth", txt, ignore.case = TRUE)
    if (grepl("入耳|耳塞|earbud|in.ear", query, ignore.case = TRUE)) eligible <- eligible & grepl("earbud|in.ear", txt, ignore.case = TRUE)
    if (grepl("头戴|over.ear", query, ignore.case = TRUE)) eligible <- eligible & grepl("over.ear|头戴", txt, ignore.case = TRUE)
  }
  primary <- p[eligible, , drop = FALSE]
  related <- p[score == 0, , drop = FALSE]
  if (nrow(primary)) {
    primary <- primary[partner_order(primary, score[eligible], query), , drop = FALSE]
  }
  if (nrow(related)) related <- related[partner_order(related, rep(0, nrow(related)), query), , drop = FALSE]
  list(primary = primary, related = related)
}

money <- function(x) sprintf("Demo $%.2f", x)

# ---- Conversation helpers -------------------------------------------------
looks_like <- function(q, pattern) grepl(pattern, q, ignore.case = TRUE, perl = TRUE)

extract_quantity <- function(q) {
  patterns <- c(
    "(?:数量|qty\\s*[:=]?|[x×])\\s*([0-9]+)",
    "([0-9]+)\\s*(?:件|个|台|pcs?|units?)"
  )
  for (pattern in patterns) {
    found <- regmatches(q, regexec(pattern, q, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(found) > 1) {
      value <- suppressWarnings(as.integer(found[2]))
      if (!is.na(value)) return(value)
    }
  }
  1L
}

extract_ordinal <- function(q) {
  found <- regmatches(q, regexec("第\\s*([0-9]+)\\s*(?:款|个|件)?", q, perl = TRUE))[[1]]
  if (length(found) > 1) return(suppressWarnings(as.integer(found[2])))
  chinese <- c("第一" = 1L, "第二" = 2L, "第三" = 3L, "第四" = 4L, "第五" = 5L,
               "第六" = 6L, "第七" = 7L, "第八" = 8L)
  for (term in names(chinese)) {
    if (grepl(term, q, fixed = TRUE)) return(chinese[[term]])
  }
  english <- c("first" = 1L, "second" = 2L, "third" = 3L,
               "fourth" = 4L, "fifth" = 5L)
  for (term in names(english)) {
    if (looks_like(q, paste0("\\b", term, "\\b"))) return(english[[term]])
  }
  NA_integer_
}

extract_id <- function(q) {
  found <- regmatches(q, regexec("#\\s*([0-9]+)", q, perl = TRUE))[[1]]
  if (length(found) > 1) return(suppressWarnings(as.integer(found[2])))
  NA_integer_
}

# Determine product from currently displayed search results. Deliberately ask
# a follow-up if several items match instead of making a silent choice.
resolve_search_item <- function(q, ranked) {
  group <- if (looks_like(q, "相关|其他商品|related|optional")) "related" else "primary"
  choices <- head(ranked[[group]], 3)
  visible <- rbind(head(ranked$primary, 3), head(ranked$related, 3))
  product_id <- extract_id(q)
  if (!is.na(product_id)) {
    if (product_id %in% visible$id) return(list(id = product_id))
    return(list(error = "该商品不在当前推荐中，请重新搜索。"))
  }
  ordinal <- extract_ordinal(q)
  if (!is.na(ordinal)) {
    if (ordinal >= 1L && ordinal <= nrow(choices)) return(list(id = choices$id[ordinal]))
    return(list(error = "当前推荐中没有这个位置的商品，请使用商品名称。"))
  }

  titles <- tolower(visible$title)
  exact_title <- which(vapply(titles, function(t) {
    nzchar(t) && grepl(t, tolower(q), fixed = TRUE)
  }, logical(1)))
  if (length(exact_title) == 1) return(list(id = visible$id[exact_title]))
  if (length(exact_title) > 1) {
    return(list(error = "匹配到多个商品，请使用快捷选项指定。"))
  }

  # A few catalog-independent hints, without pretending to understand arbitrary text.
  aliases <- list(
    list(input = "充电板|充电盘|charging pad", title = "charging pad"),
    list(input = "旅行充电器|travel charger", title = "travel charger"),
    list(input = "充电器|charger", title = "charger"),
    list(input = "降噪耳机|anc headphones", title = "anc|noise cancellation"),
    list(input = "耳塞|earbuds?", title = "earbud"),
    list(input = "耳机|headphones?|headsets?", title = "earbud|headphone|headset")
  )
  for (alias in aliases) {
    if (!looks_like(q, alias$input)) next
    hits <- which(looks_like(titles, alias$title))
    if (length(hits) == 1) return(list(id = visible$id[hits]))
    if (length(hits) > 1) {
      opts <- paste(visible$title[hits], collapse = "; ")
      return(list(error = paste("匹配到多个商品，请选择：", opts)))
    }
  }
  
  list(error = "请选择商品名称或点击加入购物车的快捷选项。")
}

render_cart_summary <- function(items, limit = NULL) {
  if (!nrow(items)) return("购物车目前为空。")
  lines <- sprintf("- **%s** × %s = %s",
                   items$title, items$qty, money(items$price * items$qty))
  total <- sum(items$price * items$qty)
  paste(c("**当前购物车**", lines,
          paste0("**合计：", money(total), "**"),
          if (!is.null(limit)) paste0("当前模拟授权上限：", money(limit)) else NULL),
        collapse = "\n")
}

# ---- Payment integration --------------------------------------------
# AcqraPay receives only server-verified order details. Keep the merchant
# secret in the R process environment and the access token on the server.
pay <- function(order) {
  secret <- Sys.getenv("LOODA_ACQRAPAY_SECRET","4A7305874FC391577C490942F93B13DF")
  if (!nzchar(secret)) stop("请配置 LOODA_ACQRAPAY_SECRET", call. = FALSE)

  gateway <- "https://leme.acqrapay.com"
  post <- function(path, payload, field, token = NULL) {
    request <- httr2::request(paste0(gateway, path))
    request <- httr2::req_body_json(request, payload)
    request <- httr2::req_timeout(request, 15)
    # Keep credential-bearing requests on the configured gateway.
    request <- httr2::req_options(request, followlocation = FALSE)
    if (!is.null(token)) request <- httr2::req_auth_bearer_token(request, token)
    body <- tryCatch({
      response <- httr2::req_perform(request)
      stopifnot(httr2::resp_status(response) %in% 200:299)
      httr2::resp_body_json(response)
    }, error = function(e) stop(paste("AcqraPay 请求失败", path), call. = FALSE))
    value <- if (is.list(body)) body[[field]] else NULL
    if (is.null(value) && is.list(body) && is.list(body$data)) value <- body$data[[field]]
    if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) {
      stop(paste("AcqraPay 响应缺少", field), call. = FALSE)
    }
    value
  }

  token <- post("/gateway/v1/connect/token", list(
    appId = Sys.getenv("LOODA_ACQRAPAY_APP_ID", "852800405816001"),
    secret = secret
  ), "accessToken")

  # Send unit prices and quantities as strings, using the immutable cart snapshot.
  price_string <- function(amount) formatC(amount, format = "f", digits = 2, decimal.mark = ".")
  items <- order$items
  product_info <- lapply(seq_len(nrow(items)), function(i) {
    list(sku = as.character(items$id[i]), productName = items$title[i],
         price = price_string(items$price[i]), quantity = as.character(items$qty[i]))
  })
  post("/gateway/v1/cashier/order", list(
    amount = price_string(order$total),
    metadata = list(card = "hide"),
    orderNo = order$order_id,
    fraudMode = "Y",
    linkMode = "session",
    expiryTime = "30",
    description = "online shopping",
    currency = order$currency,
    frontUrl = "https://jiaying0170.shinyapps.io/looda_agengtic_commerce/",
    shipping = list(
      firstName = "Jason", lastName = "Bourn",
      address = list(country = "US", city = "NewYork", postcode = "32131",
                     state = "NY", line1 = "Rd 123")
    ),
    productInfo = product_info
  ), "redirectUrl", token)
}

# The mock checkout remains available for local demos.
create_payment_session <- function(order) {
  mode <- tolower(Sys.getenv("LOODA_PAYMENT_MODE", "api"))
  if (identical(mode, "mock")) {
    return(list(mode = "mock", order_id = order$order_id))
  }
  if (identical(mode, "api")) {
    return(list(mode = "redirect", checkout_url = pay(order)))
  }
  stop("Unknown LOODA_PAYMENT_MODE; expected mock or api.")
}

# Restrict redirects to an explicitly configured HTTPS checkout origin.
allowed_checkout_url <- function(url) {
  origin <- sub("/+$", "", Sys.getenv("LOODA_PAYMENT_ALLOWED_ORIGIN", ""))
  if (!nzchar(origin) || !grepl("^https://[A-Za-z0-9.-]+(?::443)?$", origin)) return(FALSE)
  if (!is.character(url) || length(url) != 1 || is.na(url)) return(FALSE)
  identical(url, origin) || startsWith(url, paste0(origin, "/")) ||
    startsWith(url, paste0(origin, "?"))
}

# ---- UI -------------------------------------------------------------------
ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(
    tags$style(HTML("\n      body {background:#f4f7fb; color:#243145;}\n      .panel {background:white; border:1px solid #e3e9f2; border-radius:15px;\n              padding:20px; margin-bottom:17px; box-shadow:0 2px 12px rgba(23,43,77,.03);}\n      .label-muted {color:#617185; font-size:.94rem;}\n      .status-note {background:#edf3fa; border-radius:10px; padding:9px 13px; margin-bottom:13px;}\n      .gateway {max-width:740px; margin:55px auto; background:white; padding:35px;\n                border:1px solid #dfe8ef; border-radius:18px;}\n      .shiny-html-output table {font-size:.9rem;}\n      .small-label {font-size:.82rem; color:#65758a; text-transform:uppercase; letter-spacing:.04em;}\n    ")),
    tags$style(HTML(".product-card {border:1px solid #e3e9f2;border-radius:12px;padding:12px;margin:8px 0;} .product-heading {display:flex;justify-content:space-between;gap:12px;align-items:baseline;} .product-price {font-weight:700;color:#174c67;white-space:nowrap;} .partner-tag {display:inline-block;font-size:.78rem;color:#335b77;background:#eef4fa;border-radius:5px;padding:3px 7px;margin-top:6px;} .quick-area {padding:8px 4px;} .quick-wrap {display:flex;flex-wrap:wrap;gap:6px;max-height:145px;overflow:auto;} .quick-chip {border:1px solid #c4d6e4;background:white;color:#174c67;border-radius:18px;padding:6px 11px;font-size:.82rem;text-align:left;} .quick-chip:hover,.quick-chip:focus-visible {background:#e9f3fa;border-color:#487d9b;} .quick-chip:disabled {opacity:.5;}")),
    tags$script(HTML("document.addEventListener('click',function(e){var b=e.target.closest('[data-quick]');if(!b||b.disabled)return;document.querySelectorAll('[data-quick]').forEach(function(x){x.disabled=true;});Shiny.setInputValue('quick_pick',b.dataset.quick,{priority:'event'});});")),
    tags$script(HTML("\n      Shiny.addCustomMessageHandler('loodaShowGateway', function(show) {\n        var shop = document.getElementById('shopping_view');\n        var gateway = document.getElementById('gateway_view');\n        if (shop && gateway) {\n          shop.style.display = show ? 'none' : 'block';\n          gateway.style.display = show ? 'block' : 'none';\n          window.scrollTo(0, 0);\n        }\n      });\n      Shiny.addCustomMessageHandler('loodaRedirectToCheckout', function(data) {\n        if (data && typeof data.url === 'string' && data.url.startsWith('https://')) {\n          window.location.assign(data.url);\n        }\n      });\n    "))
  ),
  div(id = "shopping_view",
      div(style = "padding:24px 0 8px;",
          h2("Looda Agentic Commerce | Conversational Shopping"),
          p(class = "label-muted", "Prototype V9 · Chat-driven actions · Rule-based matching")),
      fluidRow(
        column(8,
               div(class = "panel",
                   h4("Shopping Agent"),
                   p(class = "label-muted", "Use the conversation to search, add/remove items, adjust the limit and checkout."),
                   chat_ui(
                     "shop_chat",
                     greeting = paste(
                       "你好，我是 Looda Shopping Agent（规则驱动演示版）。",
                       "告诉我你想买什么，或点击下方快捷回复开始。"
                     ),
                     placeholder = "例如：推荐100以内的降噪耳机",
                     width = "100%", height = "650px", fill = FALSE,
                     drawer = FALSE, show_history = FALSE,
                     enable_cancel = FALSE, allow_attachments = FALSE,
                     footer = uiOutput("quick_replies")
                   )
               )
        ),
        column(4,
               div(class = "panel",
                   h4("Shopping Cart"),
                   p(class = "label-muted", "All cart actions happen in the chat on the left."),
                   tableOutput("cart_table"),
                   strong(textOutput("cart_total", inline = TRUE)),
                   p(class = "label-muted", "Use the chat to review or change your cart.")
               )
        )
      ),
      p(class = "label-muted", paste("Demo product catalog:", product_file,
                                     if (tolower(Sys.getenv("LOODA_PAYMENT_MODE", "mock")) == "mock")
                                       "· No real orders or money transfers."))
  ),
  div(id = "gateway_view", style = "display:none;",
      div(class = "gateway",
          h2("LOODA | Mock Test Payment Page"),
          p(class = "label-muted",
            "This is a local demonstration of the future redirect to Looda's hosted checkout. No card information is collected."),
          tags$hr(),
          h4("Test order summary"),
          textOutput("gateway_order_id"),
          tableOutput("gateway_items"),
          h4(textOutput("gateway_total", inline = TRUE)),
          tags$hr(),
          p("Select a simulated gateway outcome to demonstrate the return flow:"),
          actionButton("mock_pay_success", "Simulate successful payment", class = "btn-success"),
          actionButton("mock_pay_fail", "Simulate failed payment", class = "btn-outline-danger"),
          actionButton("mock_pay_cancelp", "Back to shopping", class = "btn-secondary")
      )
  )
)

# ---- Server ---------------------------------------------------------------
server <- function(input, output, session) {
  empty_cart <- function() {
    data.frame(id = integer(), title = character(), price = numeric(),
               qty = integer(), stringsAsFactors = FALSE)
  }
  cart <- reactiveVal(empty_cart())
  authorization_limit <- reactiveVal(300)
  search_context <- reactiveVal(list(category = "All", budget = Inf, intent = NULL, query = ""))
  pending_checkout <- reactiveVal(NULL)  # Awaiting explicit chat confirmation
  active_order <- reactiveVal(NULL)       # Test gateway page (or API session)
  last_order <- reactiveVal("None")

  ranked_products <- reactive({
    ctx <- search_context()
    {
      result <- rank_products(ctx$category, ctx$budget, ctx$intent, ctx$query, ctx$ids)
      if (!nrow(result$primary)) result$related <- result$related[0, , drop=FALSE]
      result
    }
  })
  cart_total <- reactive(sum(cart()$price * cart()$qty))

  output$cart_table <- renderTable({
    x <- cart()
    if (!nrow(x)) return(data.frame(Status = "Cart is empty"))
    data.frame(Product = x$title,
               Qty = x$qty, Subtotal = sprintf("$%.2f", x$price * x$qty),
               check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)
  output$cart_total <- renderText(paste("Total:", money(cart_total())))

  output$gateway_order_id <- renderText({
    order <- active_order()
    if (is.null(order)) "No active order" else paste("Order ID:", order$order_id)
  })
  output$gateway_items <- renderTable({
    order <- active_order()
    if (is.null(order)) return(NULL)
    x <- order$items
    data.frame(Product = x$title, Quantity = x$qty,
               Subtotal = sprintf("$%.2f", x$price * x$qty),
               check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)
  output$gateway_total <- renderText({
    order <- active_order()
    if (is.null(order)) "" else paste("Payable amount:", money(order$total))
  })

  add_item <- function(id, qty = 1L) {
    p <- products[products$id == id, , drop = FALSE]
    if (nrow(p) != 1 || p$stock[1] <= 0) return("该商品目前不可购买。")
    if (is.na(qty) || qty < 1L || qty > 10L) return("单次添加数量须为 1–10 件。")
    current <- cart()
    i <- match(id, current$id)
    already <- if (is.na(i)) 0L else current$qty[i]
    if (already + qty > p$stock[1]) {
      return(paste0("库存不足。目前库存为 ", p$stock[1], " 件，购物车已有 ", already, " 件。"))
    }
    if (is.na(i)) {
      current <- rbind(current, data.frame(
        id = id, title = p$title[1], price = p$price[1], qty = as.integer(qty)))
    } else {
      current$qty[i] <- current$qty[i] + qty
    }
    cart(current)
    pending_checkout(NULL)  # Any cart mutation invalidates an earlier review.
    paste0("已将 **", p$title[1], "** × ", qty,
           " 加入购物车。", if (p$stock[1] < 5) " ⚠ 低库存。" else "", "\n\n", render_cart_summary(cart()))
  }

  set_cart_quantity <- function(id, qty) {
    current <- cart()
    i <- match(id, current$id)
    if (is.na(i)) return("这个商品不在购物车中。")
    if (is.na(qty) || qty < 0L || qty > 100L) return("请输入 0–100 的有效商品数量。")
    p <- products[products$id == id, , drop = FALSE]
    if (nrow(p) != 1L || qty > p$stock[1]) {
      return(paste0("无法设置该数量：商品库存为 ", if (nrow(p)) p$stock[1] else 0, " 件。"))
    }
    name <- current$title[i]
    if (qty == 0L) {
      current <- current[-i, , drop = FALSE]
    } else {
      current$qty[i] <- as.integer(qty)
    }
    cart(current)
    pending_checkout(NULL)
    paste0("已将 **", name, "** 的数量改为 **", qty, "**。\n\n", render_cart_summary(cart()))
  }

  remove_item <- function(id, qty = 1L) {
    current <- cart()
    i <- match(id, current$id)
    if (is.na(i)) return("该商品目前不在购物车中。")
    if (is.na(qty) || qty < 1L || qty > 10L) return("单次移除数量须为 1–10 件。")
    name <- current$title[i]
    removed <- min(qty, current$qty[i])
    current$qty[i] <- current$qty[i] - removed
    current <- current[current$qty > 0, , drop = FALSE]
    cart(current)
    pending_checkout(NULL)
    paste0("已移除 **", name, "** × ", removed, "。\n\n", render_cart_summary(cart()))
  }

  start_checkout <- function() {
    if (!nrow(cart())) return("购物车为空，请先添加商品。")
    if (cart_total() > authorization_limit()) {
      return(paste0("购物车合计 ", money(cart_total()),
                    "，超过当前模拟授权上限 ", money(authorization_limit()),
                    "。你可以修改购物车，或明确输入 **设置支付上限500**。"))
    }
    snapshot <- cart()
    # Reuse this reference when retrying confirmation after a gateway error.
    order_id <- paste0("ORDER", paste(as.character(openssl::rand_bytes(16)), collapse = ""))
    pending_checkout(list(items = snapshot, total = cart_total(),
                          limit = authorization_limit(), order_id = order_id))
    paste0("**订单确认（尚未付款）**\n\n",
           render_cart_summary(snapshot, authorization_limit()),
           "\n\n**收货信息：** Jason Bourn · NewYork, US",
           "\n\n如确认前往支付页面，请输入 **确认结账**；否则输入 **取消结账**。")
  }

  confirm_checkout <- function() {
    pending <- pending_checkout()
    if (is.null(pending)) return("目前没有等待确认的订单，请先输入 **结账**。")
    if (!identical(pending$items, cart()) || !isTRUE(all.equal(pending$total, cart_total()))) {
      pending_checkout(NULL)
      return("购物车内容已变化，原订单确认已失效。请重新输入 **结账**。")
    }
    if (pending$total > authorization_limit()) {
      pending_checkout(NULL)
      return("订单金额超出当前授权上限。请调整上限或购物车后重新结账。")
    }

    order <- list(
      order_id = pending$order_id,
      items = pending$items,
      total = pending$total,
      currency = Sys.getenv("LOODA_CURRENCY", "USD"),
      status = "awaiting_payment"
    )
    # Server-side revalidation; do not trust a client-supplied amount.
    current_product <- match(order$items$id, products$id)
    if (anyNA(current_product) ||
        any(order$items$qty > products$stock[current_product]) ||
        !isTRUE(all.equal(order$total, sum(order$items$price * order$items$qty)))) {
      pending_checkout(NULL)
      return("订单校验未通过。请重新搜索商品并发起结账。")
    }

    payment <- tryCatch(create_payment_session(order), error = function(e) e)
    if (inherits(payment, "error")) {
      return(paste0("Checkout 无法创建：", conditionMessage(payment),
                    "。购物车保持不变。"))
    }
    if (identical(payment$mode, "mock")) {
      pending_checkout(NULL)
      active_order(order)
      last_order(paste(order$order_id, "| Awaiting mock payment |", money(order$total)))
      session$sendCustomMessage("loodaShowGateway", TRUE)
      return(paste0("已创建测试订单 `", order$order_id,
                    "`。现在进入 **模拟 Looda 支付页面**（不发生真实扣款）。"))
    }
    if (identical(payment$mode, "redirect")) {
      pending_checkout(NULL)
      last_order(paste(order$order_id, "| Payment pending (redirected) |", money(order$total)))
      session$sendCustomMessage("loodaRedirectToCheckout", list(url = payment$checkout_url))
      return("正在跳转至 AcqraPay 支付页面。订单正在等待支付。")
    }
    "API 没有返回允许的 HTTPS 支付地址。请检查接口和 LOODA_PAYMENT_ALLOWED_ORIGIN。"
  }

  handle_query <- function(q, selected_id = NULL, action = NULL) {
    q <- trimws(q)
    if (!nzchar(q)) return()
    reply <- NULL
    if (!is.null(active_order())) return()
    if (!is.null(action) && identical(action, "add")) {
      chat_append("shop_chat", add_item(selected_id, 1L))
      return()
    }
    if (!is.null(action) && identical(action, "remove")) {
      chat_append("shop_chat", remove_item(selected_id, 1L))
      return()
    }

    # 1. Explicit confirmation/cancellation takes priority in checkout state.
    if (looks_like(q, "^(确认结账|确认支付|确认下单|confirm checkout|confirm order|proceed)[!！。.]?$")) {
      reply <- confirm_checkout()
      chat_append("shop_chat", reply)
      return()
    }
    if (looks_like(q, "^(取消结账|取消支付|cancel checkout|cancel order)[!！。.]?$")) {
      pending_checkout(NULL)
      chat_append("shop_chat", "已取消本次结账确认。购物车中的商品仍然保留。")
      return()
    }

    # 2. Manage simulated authorisation limit through chat only.
    if (looks_like(q, "上限|limit|授权额度")) {
      hits <- regmatches(q, regexec("([0-9]+(?:\\.[0-9]+)?)", q, perl = TRUE))[[1]]
      if (length(hits) > 1) {
        amount <- suppressWarnings(as.numeric(hits[2]))
        if (is.finite(amount) && amount > 0 && amount <= 1000000) {
          authorization_limit(amount)
          pending_checkout(NULL)
          reply <- paste0("模拟支付授权上限已设置为 **", money(amount),
                          "**。如需继续，请输入 **结账** 重新确认订单。")
        } else reply <- "请输入 0 到 1,000,000 之间的有效正数。"
      } else reply <- paste0("当前模拟支付授权上限为 ", money(authorization_limit()),
                           "。例如可以输入 **设置支付上限500**。")
      chat_append("shop_chat", reply)
      return()
    }

    # 3. Cart: view, add, remove, change quantity, clear via chat.
    if (looks_like(q, "重置搜索|重置筛选|重新搜索|reset filters|reset search")) {
      search_context(list(category = "All", budget = Inf, intent = NULL, query = ""))
      pending_checkout(NULL)
      chat_append("shop_chat", "已重置搜索条件。购物车不受影响。")
      return()
    }
    if (looks_like(q, "(?:数量|qty|quantity).{0,12}(?:改为|改成|调整为|设为|设置为|to|=)|(?:改为|改成).{0,8}[0-9]+\\s*(?:件|个|台)")) {
      current <- cart()
      id <- extract_id(q)
      if (is.na(id)) {
        pos <- extract_ordinal(q)
        if (!is.na(pos) && pos >= 1L && pos <= nrow(current)) id <- current$id[pos]
      }
      if (is.na(id)) {
        hits <- which(vapply(tolower(current$title), function(t) grepl(t, tolower(q), fixed=TRUE), logical(1)))
        if (length(hits)==1L) id <- current$id[hits]
      }
      qty_match <- regmatches(q, regexec("(?:改为|改成|调整为|设为|设置为|to|=)\\s*([0-9]+)", q, perl = TRUE, ignore.case = TRUE))[[1]]
      if (is.na(id) || length(qty_match) < 2) {
        reply <- "请指定购物车商品和目标数量，例如 **把第一款数量改为2**。"
      } else {
        qty <- suppressWarnings(as.integer(qty_match[2]))
        reply <- set_cart_quantity(id, qty)
      }
      chat_append("shop_chat", reply)
      return()
    }
    if (looks_like(q, "清空购物车|清除购物车|clear cart|empty cart")) {
      cart(empty_cart())
      pending_checkout(NULL)
      chat_append("shop_chat", "已清空购物车。")
      return()
    }
    if (looks_like(q, "查看购物车|我的购物车|购物车里|cart total|show cart|view cart|what.s in my cart")) {
      chat_append("shop_chat", render_cart_summary(cart(), authorization_limit()))
      return()
    }
    if (looks_like(q, "移除|删除|去掉|拿掉|remove|delete from cart")) {
      if (!nrow(cart())) {
        reply <- "购物车为空，没有可以删除的商品。"
      } else {
        id <- extract_id(q)
        if (is.na(id)) {
          pos <- extract_ordinal(q)
          if (!is.na(pos) && pos >= 1L && pos <= nrow(cart())) id <- cart()$id[pos]
        }
        if (is.na(id)) {
          titles <- tolower(cart()$title)
          hits <- which(vapply(titles, function(t) grepl(t, tolower(q), fixed = TRUE), logical(1)))
          if (length(hits) == 1L) id <- cart()$id[hits]
        }
        if (is.na(id)) {
          reply <- "请指定要移除的商品名称，或点击快捷选项。"
        } else {
          reply <- remove_item(id, extract_quantity(q))
        }
      }
      chat_append("shop_chat", reply)
      return()
    }
    if (looks_like(q, "加入|添加|放进购物车|加进购物车|\\badd\\b|\\bput\\b")) {
      resolved <- resolve_search_item(q, ranked_products())
      reply <- if (!is.null(resolved$error)) resolved$error else add_item(resolved$id, extract_quantity(q))
      chat_append("shop_chat", reply)
      return()
    }

    # 4. Checkout requested from the conversation, not from a standalone button.
    if (looks_like(q, "结账|结算|下单|checkout|去付款|去支付|pay now")) {
      chat_append("shop_chat", start_checkout())
      return()
    }

    # 5. Rule-based product search (context maintained between turns).
    category <- parse_category(q, unique(products$category))
    budget <- parse_budget(q)
    intent <- parse_product_intent(q)
    preference <- looks_like(q, "降噪|蓝牙|无线|入耳|头戴|anc|wireless|bluetooth|over.ear|in.ear")
    previous <- search_context()
    if (looks_like(q, "^(你好|您好|谢谢|hi|hello|thanks)[!！。.]?$")) {
      chat_append("shop_chat", "您好！请告诉我您想购买的商品。")
      return()
    }
    # Remove only supported generic search words. Residual text must match catalog metadata.
    residual <- tolower(q)
    residual <- gsub("(?:预算|价格|budget|price|under|below|less than|不超过|少于|提高到|降低到|调整为|改为)\\s*[:：$]?\\s*[0-9]+(?:\\.[0-9]+)?|[0-9]+(?:\\.[0-9]+)?\\s*(?:元|新币|sgd|美元|dollars?)?\\s*(?:以内|以下)|\\$[0-9]+(?:\\.[0-9]+)?", " ", residual, perl=TRUE)
    residual <- gsub("预算|价格|budget|price|以内|以下|元|新币|美元", " ", residual, perl=TRUE)
    residual <- gsub("推荐|帮我|我想|我需要|我|想买|购买|买|找一下|查找|搜索|有没有|有卖|请问|请|有什么|看看|的|吗|呢|最便宜|便宜一点|\\b(?:please|recommend|find|search|for|show|me|i|want|need|buy|a|an|the|cheapest|cheaper|products?)\\b", " ", residual, perl=TRUE)
    residual <- gsub("降噪|蓝牙|无线|入耳|头戴|\\b(?:anc|wireless|bluetooth|over.ear|in.ear|noise.cancel(?:ling|lation)?)\\b", " ", residual, perl=TRUE)
    # Keep model numbers by checking the original request for full catalog titles first.
    title_hits <- vapply(tolower(products$title), function(t) nzchar(t) && grepl(t, tolower(q), fixed=TRUE), logical(1))
    for (term in unique(unlist(category_aliases))) {
      pattern <- if (grepl("^[a-z]+$", term)) paste0("\\b", term, "s?\\b") else term
      residual <- gsub(pattern, " ", residual, perl=TRUE)
    }
    residual <- trimws(gsub("[[:punct:][:space:]，。！？￥]+", " ", residual, perl=TRUE))
    # Unknown model numbers are not treated as budget or generic category searches.
    model_number <- is.null(budget) && grepl("[0-9]", q) && !any(title_hits)
    explicit <- !is.null(category) || !is.null(intent) || any(title_hits) || nzchar(residual) || model_number
    ids <- NULL
    if (any(title_hits)) {
      ids <- products$id[title_hits]
      category <- NULL; intent <- NULL
    } else if (nzchar(residual) || model_number) {
      hay <- tolower(paste(products$title, products$brand, products$merchant_name, products$description))
      terms <- strsplit(residual, " +")[[1]]
      hits <- rep(!model_number && length(terms)>0 && nzchar(residual), nrow(products))
      for (term in terms) hits <- hits & grepl(term, hay, fixed=TRUE)
      ids <- products$id[hits]
    }
    if (!explicit && !preference && !price_first(q) && is.null(budget)) {
      chat_append("shop_chat", "抱歉，我暂时无法理解您的需求，可以换一种方式描述吗？")
      return()
    }
    if (!explicit && !searched()) {
      chat_append("shop_chat", "请先告诉我您想购买什么商品。")
      return()
    }
    next_ctx <- list(
      category = if (explicit) if (is.null(category)) "All" else category else previous$category,
      budget = if (!is.null(budget)) budget else previous$budget,
      intent = if (explicit) intent else previous$intent,
      query = if (explicit) q else paste(previous$query, q),
      ids = if (explicit) ids else previous$ids
    )
    search_context(next_ctx)
    searched(TRUE)
    pending_checkout(NULL)
    result <- ranked_products()
    primary <- head(result$primary, 3)
    related <- head(result$related, 3)
    if (!nrow(primary)) {
      all_matches <- rank_products(next_ctx$category, Inf, next_ctx$intent, next_ctx$query, next_ctx$ids, TRUE)$primary
      in_budget <- all_matches[all_matches$price <= next_ctx$budget, , drop=FALSE]
      reply <- if (!nrow(all_matches)) "很抱歉，平台暂时没有该商品的信息。" else if (!nrow(in_budget)) "很抱歉，暂时没有符合您预算的商品。" else "很抱歉，该商品目前暂时缺货。"
    } else {
      header <- paste0("为你找到 **", nrow(result$primary), "** 款匹配商品：")
      describe <- function(p) {
        sprintf("- **%s** — %s\n  \n  品牌：%s · 店家：%s%s%s",
                p$title, money(p$price), p$brand, p$merchant_name,
                ifelse(p$looda_partner, " · **Looda Partner**（合作推荐）", ""),
                ifelse(p$stock < 5, " · ⚠ 低库存", ""))
      }
      lines <- describe(primary)
      header <- paste(header, if (price_first(next_ctx$query)) "按最低价格排序。" else "符合条件的 Looda 合作商品优先展示（商业合作推荐）。")
      extras <- if (nrow(related)) c("\n其他同类商品（不代表配件兼容）：", describe(related)) else NULL
      reply <- paste(c(header, lines, extras, "\n可以点击下方快捷回复选择商品，也可以直接输入商品名称。"), collapse = "\n")
    }
    chat_append("shop_chat", reply)
  }

  # Quick replies are state-derived and versioned. IDs remain internal.
  quick_version <- reactiveVal(0L)
  searched <- reactiveVal(FALSE)
  quick_options <- reactive({
    opts <- list()
    push <- function(label, text = label, action = "text", id = NA_integer_) {
      opts[[length(opts)+1L]] <<- list(label=label, text=text, action=action, id=id)
    }
    if (!is.null(active_order())) return(opts)
    if (!is.null(pending_checkout())) {
      push("确认结账"); push("取消结账"); return(opts)
    }
    if (!searched()) {
      push("推荐100以内的耳机"); push("推荐700以内的手机"); push("推荐700以内的笔记本")
    } else {
      p <- rbind(head(ranked_products()$primary, 3), head(ranked_products()$related, 3))
      for (i in seq_len(nrow(p))) {
        name <- paste(p$title[i], "·", p$merchant_name[i])
        push(paste("加入", name), paste("加入", name), "add", p$id[i])
      }
      if (nrow(p)) push("最便宜的") else push("推荐100以内的耳机")
      push("重置搜索")
    }
    if (nrow(cart())) {
      push("查看购物车"); push("结账")
      for (i in seq_len(nrow(cart()))) push(paste("移除一件", cart()$title[i]), action="remove", id=cart()$id[i])
      if (cart_total() > authorization_limit()) push(paste0("设置支付上限", ceiling(cart_total())))
    }
    opts
  })
  output$quick_replies <- renderUI({
    opts <- quick_options(); version <- quick_version()
    div(class="quick-area", span(class="small-label", "快捷回复 · Quick replies"),
        div(class="quick-wrap", lapply(seq_along(opts), function(i) {
          tags$button(type="button", class="quick-chip", opts[[i]]$label,
                      `data-quick`=paste(version, i, sep=":"))
        })))
  })
  run_query <- function(q, id=NULL, action=NULL) {
    quick_version(quick_version()+1L)
    if (looks_like(q, "重置搜索|重置筛选|重新搜索|reset filters|reset search")) searched(FALSE)
    handle_query(q, id, action)
  }
  observeEvent(input$shop_chat_user_input, run_query(input$shop_chat_user_input))
  observeEvent(input$quick_pick, {
    parts <- strsplit(as.character(input$quick_pick), ":", fixed=TRUE)[[1]]
    if (length(parts)!=2L) return()
    v <- suppressWarnings(as.integer(parts[1])); i <- suppressWarnings(as.integer(parts[2]))
    opts <- quick_options()
    if (is.na(v) || is.na(i) || v != quick_version() || i < 1L || i > length(opts)) return()
    choice <- opts[[i]]
    chat_append("shop_chat", choice$text, role="user")
    run_query(choice$text, choice$id, choice$action)
  })

  # Sandbox browser return: display the reported result, not a verified payment.
  observeEvent(session$clientData$url_search, {
    params <- shiny::parseQueryString(session$clientData$url_search)
    status <- params$status
    order_no <- params$orderNo
    if (length(status) != 1L || length(order_no) != 1L) return()
    if (!status %in% c("successed", "failed")) return()
    if (!grepl("^ORDER[A-Za-z0-9]{1,80}$", order_no)) return()
    outcome <- if (status == "successed") "Success reported" else "Failure reported"
    last_order(paste(order_no, "|", outcome, "(Sandbox; unverified)"))
    chat_append("shop_chat", paste0(
      if (status == "successed") "**测试支付页面返回成功**" else "**测试支付页面返回失败**",
      "：订单 `", order_no, "`。此结果来自页面回传，尚未经过后台查单核实。"))
  }, ignoreNULL = TRUE, once = TRUE)

  # Mock gateway callbacks. Real payment results must be reconciled server-side.
  back_from_gateway <- function(message, outcome, clear = FALSE) {
    order <- active_order()
    if (is.null(order)) return()
    last_order(paste(order$order_id, "|", outcome, "|", money(order$total)))
    quick_version(quick_version()+1L)
    if (clear) cart(empty_cart())
    active_order(NULL)
    pending_checkout(NULL)
    session$sendCustomMessage("loodaShowGateway", FALSE)
    chat_append("shop_chat", message)
  }
  observeEvent(input$mock_pay_success, {
    order <- active_order()
    if (is.null(order)) return()
    back_from_gateway(paste0("**模拟支付成功**：订单 `", order$order_id,
                             "`，总额 ", money(order$total),
                             "。仅为演示，未发生真实资金交易。"),
                      "Success (MOCK)", clear = TRUE)
  })
  observeEvent(input$mock_pay_fail, {
    back_from_gateway("**模拟支付失败**：购物车已保留，可以修改商品后重新发起结账。",
                      "Failed (MOCK)", clear = FALSE)
  })
  observeEvent(input$mock_pay_cancel, {
    back_from_gateway("已离开模拟支付页面。购物车仍然保留。",
                      "Cancelled (MOCK)", clear = FALSE)
  })
}

shinyApp(ui = ui, server = server)

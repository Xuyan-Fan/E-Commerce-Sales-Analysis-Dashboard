#Group 2
#Xuyan Fan UID: 206661272
#Shuran Jia UID: 806710255

library(shiny)
library(readr)
library (bslib)
library(shinyFeedback)
library(dplyr)
library(geobr)
library(sf)
library(ggplot2)

#setwd("C:\\Users\\fxy04\\Documents\\stats 20\\Project\\R_final_project")
category <- read_csv("category_with_broad.csv")
state <- read_csv("state.csv")
state_english <- read.csv("state_with_english.csv")
date_list <- read_csv("Date.csv")
date <- date_list$Date_Range 
date<- as.Date(
  paste0(date_list$Date_Range, "-01"),
  format = "%Y-%m-%d"
)
data <- read.csv("final_data_really.csv")
category_list <- unique(category$broad_category)







ui <- navbarPage(
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    primary = "#5366BC",
    base_font = font_google("Lato"),
    heading_font = font_google("Bree Serif"),
    bg = "#FFFFFF",
    fg = "#06182A"
  ),                                                                             ## define website theme
  title = "E-commerce Product Analysis",
  id = "main_nav",
  
  # ============== 1) Overview =================
  tabPanel(
    title = "Overview",
    fluidRow(
      column(12,
             verbatimTextOutput("proposal")
      )
    ),
    fluidRow(
      column(4,
             verbatimTextOutput("product_list")
      ),
      column(4,
             verbatimTextOutput("date")
      ),
      column(4,
             verbatimTextOutput("region")
      )
    )
  ),
  
  # ============== 2) Products =================
  tabPanel(
    shinyFeedback::useShinyFeedback(),
    title = "Products",
    tabsetPanel(
      tabPanel(
        "Basic",                                                                ## product的basic分页
        sidebarLayout(
          sidebarPanel(
            selectInput("product_list", "Category List",                              ## category list input
                        choices = category_list),
            textInput("cost_price", "Enter Cost Price",                               ## cost price input
                      placeholder = "cost price"),
            dateRangeInput("date_range", "Select Date", min = min(date_list$Date_Range), max = max(date_list$Date_Range), 
                           format = "yyyy-mm", start = min(date_list$Date_Range), end = max(date_list$Date_Range)),                              ##date range input
            selectInput("region", "Select region",                                    ## region input
                        choices = state$state,
                        selected = "SP"),                                              ##考虑在state的list里面加一个Brazil的选项
            textOutput("not_positive")                                                ## output warning when enter a 0 or negative number
          ),
          mainPanel(                                                                ## KPI Table output
            fluidRow(
              column(
                6,
                h4("KPI"),
                tableOutput("kpi_info"),
              ),
              column(
                6,
                h4("Reminder:"),
                verbatimTextOutput("reminder")
              )
            ),
            h4("Sales Graph"),                                                        ## Sales graph output (line chart)
            plotOutput("sales_graph")
          )
        )
      ),
      tabPanel(                                                                 ## product rank 分页
        "Rank",                                                                     ## date range input
        sidebarLayout(                                                              ##需要洗出来一列没有date的数据
          sidebarPanel(
            sliderInput(
              inputId = "rank_date_range",
              label   = "Choose date range",
              min     = min(date),
              max     = max(date),
              value   = range(date),
              timeFormat = "%Y-%m",
              step = 30      
            )
          ),
          mainPanel(
            h4("Rank of All Category"),                                             ## rank table output
            tableOutput("top10")
          )
        )
      ),
    )
  ),
  
  
  # ============== 3) Customers ================
  tabPanel(
    title = "Customers",
    sidebarLayout(
      sidebarPanel(
        selectInput("segmentation", "Segmentation",
                    choices = c("Payment Method","Location","Frequency of Purchase","Amount of Purchase"),
                    multiple = F, selected = "Payment Method"),
        selectInput("product_list_3", "Category List", choices = category_list),
      ),
      mainPanel(
        plotOutput("graph", height = "500px"),    #click = "plot_click"
        tableOutput("info")
      )
    )
  ),
  
  # ============== 4) Reviews ==================
  tabPanel(
    title = "Reviews",
    sidebarLayout(
      sidebarPanel(
        selectInput("product_list_4", "Category List", choices = category_list, selected = "Health & Beauty"),
        dateRangeInput("date_range", "Select Date", min = min(date_list$Date_Range), max = max(date_list$Date_Range), 
                       format = "yyyy-mm", start = min(date_list$Date_Range), end = max(date_list$Date_Range)) 
      ),
      mainPanel(
        h4("Rating Score"),
        plotOutput("rating", width = "700px", height = "400px"),
        h4("Customer Rating Rank"),
        tableOutput("rating_top_10")
      )
    )
  )
)







server <- function(input, output, session){
  
  # -------- Overview --------
  output$proposal <- renderText("Proposal:\n
                                Users can learn about the product overview by selecting products, periods, or trends on the webpage. 
                                We build dashboards to visualize KPIs such as sales, profits, orders and so on. 
                                We use a model to segment customers to analyze the main target customers and primary purchasing channels for the product. 
                                Helping users to make a better sales strategy and analyse advantages and disadvantages to increase revenue and profit. 
                                Help users make business decisions by predicting the future trend of the products.")
  output$product_list <- renderText({
                                paste(c("Category List:\n", category_list), collapse = "\n")
                                    })                                                                              ## 调整product list格式，分两列
  output$date <- renderText(paste(c("Date Range:\n", date_list$Date_Range), collapse = "\n"))                            ## date range
  output$region <- renderText({
                          paste(c("Region:\n", paste(state_english$state, "-", state_english$state_english)), collapse = "\n")
                              })                                                                                    ## region overview                                       
  
  # -------- Products --------
  non_negative <- reactive({
    num <- as.numeric(input$cost_price)
    non_neg <- input$cost_price > 0 && !is.na(num)
    shinyFeedback::feedbackWarning("cost_price", !non_neg, "Enter a valid positive number")
    req(non_neg)
  })
  
  output$not_positive <- renderText(non_negative())
  
  
  basic_filtered <- reactive({
    d <- data
    if (!is.null(input$product_list) && length(input$product_list) > 0) {       # 按 Category List 过滤
      d <- d[d$board_name %in% input$product_list, ]
    }
    
    if (!is.null(input$region) && input$region != "") {                         # 按 Region 过滤
      d <- d[d$customer_state == input$region, ]
    }
    
    if (!is.null(input$date_range[1]) && !is.na(input$date_range[1])) {         # 按日期过滤
      d <- d[as.Date(d$order_purchase_timestamp) >= input$date_range[1] &
               as.Date(d$order_purchase_timestamp) <= input$date_range[2], ]
    }
    d
  })
  
  output$kpi_info <- renderTable({                                              # KPI info
    d <- basic_filtered()
    if (nrow(d) == 0) {
      return(data.frame(
        KPI = c("Total Sales", "Total Orders", "Total Profit",
                "Average Order Value", "Repeat Purchase Rate"),
        Value = NA
      ))
    }
    total_sales <- sum(d$price, na.rm = TRUE)                                  # KPI Total Sales
    total_orders <- length(unique(d$order_id))                                  # KPI Total Orders
    
    cost_price <- as.numeric(input$cost_price)                                  # KPI Total Profit
    if (is.na(cost_price) | cost_price <= 0) {                                                 
      total_profit <- NA
    } else {
      # 总件数 = 行数（因为没有 quantity 列）
      total_units <- nrow(d)
      # 总利润 = 总销售额 - 总成本
      total_profit <- total_sales - cost_price * total_units
    }                                                                            
    
    if (total_orders > 0) {                                                     # KPI Average Order Value
      AOV <- total_sales / total_orders
    } else {
      AOV <- NA
    }
    # KPI Repeat Purchase Rate
    freq_by_cust <- table(d$customer_id)                                      # 每个客户的订单数
    repeat_rate <- sum(freq_by_cust >= 2) / length(freq_by_cust)
    
    data.frame(
      KPI = c("Total Sales", "Total Orders", "Total Profit",
              "Average Order Value", "Repeat Purchase Rate"),
      Value = c(
        round(total_sales, 2),
        total_orders,
        if (is.na(total_profit)) NA 
        else round(total_profit, 2),
        if (is.na(AOV)) NA 
        else round(AOV, 2),
        if (is.na(repeat_rate)) NA 
        else round(repeat_rate, 3)
      )
    )
  })
  
  output$sales_graph <- renderPlot({                                            ## Sales Trend Graph
    d <- basic_filtered()
    if (nrow(d) == 0) {
      plot(1, type = "n", xlab = "", ylab = "", axes = FALSE)
      title("No data for selected filters")
    } else {
      order_date <- as.Date(d$order_purchase_timestamp)
      month_str <- format(order_date, "%Y-%m")
      sales_by_month <- tapply(d$price, month_str, sum, na.rm = TRUE)
      
      month_labels <- names(sales_by_month)
      x_dates <- as.Date(paste0(month_labels, "-01"))
      y_sales <- as.numeric(sales_by_month)
      
      start_date <- format(input$date_range[1], "%Y-%m")
      end_date   <- format(input$date_range[2], "%Y-%m")
      
      plot(x_dates, y_sales,
           type = "o",
           pch = 20,
           xlab = "Month", ylab = "Total Sales",
           main = paste("Sales Trend for", input$product_list, " in ", input$region, " during ", start_date, " to ", end_date),
           xaxt = "n", col = "blue")
      axis(1, at = x_dates, labels = month_labels, las = 2, cex.axis = 0.7)
    }
  })
  
  output$state_english_name_table <- renderTable({
    state_english
  })
  
  output$reminder <- renderText({
    print("Fewer month does not display because these months did not have data in database.")
  })
  
  
  # ===== Rank 页的数据过滤（只按日期过滤）=====
  rank_filtered <- reactive({
    filtered_data <- data
    order_date_only <- as.Date(filtered_data$order_purchase_timestamp)
    start_date <- input$rank_date_range[1]
    end_date <- input$rank_date_range[2]
    
    filtered_data <- filtered_data[order_date_only >= start_date & order_date_only <= end_date, ]
    filtered_data
  })
  
  output$top10 <- renderTable({                                                 ## top 10 rank
    d <- rank_filtered()
    
    all_category_names <- unique(d$board_name)
    category_name_list <- c()
    total_sales_list <- c()
    
    for (i in 1:length(all_category_names)) {
      current_category_name <- all_category_names[i]
      current_category_rows <- d[d$board_name == current_category_name, ]
      current_total_sales <- sum(current_category_rows$price,na.rm = T)
      
      category_name_list <- c(category_name_list, current_category_name)
      total_sales_list <- c(total_sales_list, current_total_sales)
    }
    
    result <- data.frame(
      category_name = category_name_list,
      total_sales = total_sales_list
    )
    
    order_index <- order(result$total_sales, decreasing = TRUE)
    result_sorted <- result[order_index, ]
    top10_categories <- head(result_sorted, 10)
    top10_categories$rank <- c(1:9)
    top10_categories <- top10_categories[, c("rank", "category_name", "total_sales")]
    top10_categories
  })               
  

  
  # -------- Customers --------
  
  #filter_data <- data[data$board_name == input$product_list_3, ]
  output$graph <- renderPlot({                                                  ## segmentation graph
    filter_data <- data[data$board_name == input$product_list_3, ]
    
    
    
  
    for(i in input$segmentation)
    {
      if(i == "Payment Method")
      {
          barplot(table(data$payment_type[data$board_name == input$product_list_3]), main = paste("Payment Methods for", input$product_list_3), xlab = "Payment Method", ylab = "Method Using Amount", 
              col = c("#E1A2A1", "#CDDFF2", "#ACCB90", "#EECFCF"))
      }
      else if(i == "Location")
      {
        state_count <- filter_data %>%
          count(customer_state) %>%
          rename(abbrev_state = customer_state,
                 count = n)
        
        
        br_states <- geobr::read_state(year = 2019)
        br_states_join <- br_states %>%
          left_join(state_count, by = "abbrev_state")
        
        location_map <- ggplot(br_states_join) +
          geom_sf(aes(fill = count), color = "white", size = 0.2) + 
          scale_fill_gradient(
            low = "#e0f3f8",
            high = "#08589e",
            na.value = "black",
            name = "Customers"
          ) +
          labs(
            titile = "Customer Distribution by Brazilian State",
            subtitle = paste("Category: ", input$product_list_3)
          ) +
          theme_void() +
          theme(
            plot.title = element_text(hjust = 0.5, face = "bold"),
            plot.subtitle = element_text(hjust = 0.5)
          )
        
        print(location_map)
      }
      else if(i == "Frequency of Purchase")
      {
        freq<- table(filter_data$customer_unique_id)
        freq_dist <- as.numeric(freq)
        purchase_plot <- ggplot(data.frame(freq_dist), aes(x = freq_dist)) +
          geom_histogram(binwidth = 1, fill = "#CDDFF2", color = "white") +
          coord_cartesian(xlim = c(0,15)) + 
          labs(title = "Frequency of Purchase", x = "Times Purchase", y = "Number of Customers")
        
        print(purchase_plot)
      }
      else if(i == "Amount of Purchase")                                        ##  how much they buy
      {
        range_0_100 <- c()
        range_100_200 <- c()
        range_200_300 <- c()
        range_300_400 <- c()
        range_400_500 <- c()
        range_over_500 <- c()
        
        for(i in as.numeric(filter_data$payment_value)){
          
          if (i > 0 & i <= 100){
            range_0_100 <- c(range_0_100, i)
          }
          else if (i > 100 & i <= 200){
            range_100_200 <- c(range_100_200, i)
          }
          else if (i > 200 & i <= 300){
            range_200_300 <- c(range_200_300, i)
          }
          else if (i > 300 & i <= 400){
            range_300_400 <- c(range_300_400, i)
          }
          else if (i > 400 & i <= 500){
            range_400_500 <- c(range_400_500, i)
          }
          else if (i > 500){
            range_over_500 <- c(range_over_500, i)
          }
        }
        
        range <- c(length(range_0_100), length(range_100_200), length(range_200_300), length(range_300_400),length(range_400_500), length(range_over_500))
        lab <- c("range 0 to 100", "range 100 to 200", "range 200 to 300", "range 300 to 400", "range 400 to 500", "range over 500")
        pct <- round(as.numeric(range)/sum(as.numeric(range))*100)
        labs <- paste(lab," ", pct, "% ", sep = "")
        pie(range, labels = labs, main="Pie Chart of Payment Amount")
      }
    }
  })
  # -------- Reviews --------
  output$rating <- renderPlot({                                                 ## rating trend
    sub_data <- data[data$board_name == input$product_list_4 & as.Date(data$order_purchase_timestamp) >= input$date_range[1] 
                     & as.Date(data$order_purchase_timestamp) <= input$date_range[2],]
    barplot(table(sub_data$review_score.x), 
            main = paste(input$product_list_4, "rating bar plot"), xlab = "score from 1 to 5 (5 is the highest score)", ylab = "review score amount", xlim = c(0, 6), ylim = c(0, 8000),
            col = c("#E1A2A1", "#CDDFF2", "#ACCB90", "#EECFCF"))
  })
  
  output$rating_top_10 <- renderTable({                                         ## rating top 10
    
    ## =========== cleaning data to make a subset that match the time that user selected =============
    sub_data_1 <- data[as.Date(data$order_purchase_timestamp) >= input$date_range[1] 
                     & as.Date(data$order_purchase_timestamp) <= input$date_range[2],]
    
    ##     ========= weighted to make a rank ==================
    
    weights <- c(`1` = 0.2, `2` = 0.4, `3` = 0.6, `4` = 0.8, `5` = 1.0)         ## AI guide to generate
    
    rating_rank <- sub_data_1 %>%
      filter(!is.na(review_score.x)) %>%
      group_by(board_name) %>%     # 按照类别分成 8 组
      summarise(
        n_rating = n(),            # 每类多少条评分
        weighted_rating = {
          sw <- weights[as.character(review_score.x)]
          sum(review_score.x * sw) / sum(sw)
        }
      ) %>%
      arrange(desc(weighted_rating))   # 排序（可选）
    
    rank <- data.frame(c(1:9), rating_rank$board_name, rating_rank$weighted_rating)
    colnames(rank) <- c("Ranking", "Category Name", "Weighted Rating")
    rank
  })
}

shinyApp(ui, server)

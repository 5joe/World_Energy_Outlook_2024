plot_region_summary <-
function(data){
  
  data <- data %>% 
    group_by(REGION) %>% 
    summarise(total_value = sum(VALUE, na.rm = TRUE))
  
  
  p <- ggplot(data, aes(x = REGION, y = total_value, text = paste("Region:", REGION,"<br>Value:", total_value))) +
    geom_col(fill = "steelblue") +                           # geom_col() uses the y values directly
    labs(title = "Total Value by Region",
         x = "Region",
         y = "Total Value") +
    scale_y_continuous(
      trans = "log10",
      labels = scales::comma) + 
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
 return(ggplotly(p, tooltip = "text"))
  
}
plot_region_product_summary <-
function(data){
  
  data <- data %>% 
    group_by(PRODUCT) %>% 
    summarize(total_value = sum(VALUE, na.rm = TRUE))
  #View(region_product_summary)
 m <-  ggplot(data, aes(x = PRODUCT, y = total_value, text = paste("Product:", PRODUCT, "<br>Value:", total_value))) +
    geom_col(fill = "steelblue") +
    labs(title = "Total Value by Product",
         x = "Product",
         y = "Total Value") +
    scale_y_continuous(
      trans = "log10",
      labels = scales::comma
    )+
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
 
 ggplotly(m, tooltip = "text")
  
}
plot_cat_co2_total <-
function(data){

    ggplot(data, aes(x = REGION)) +
      geom_bar(aes(fill = CATEGORY)) +
      labs(title = "Count of Regions", x = "Region", y = "Count") +
      scale_y_continuous(
        labels = scales::comma
      )+
      theme_minimal()+
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
}
plot_year_product_counts <-
function(data){
  
  
  # Summarise VALUE per PRODUCT per YEAR
  year_product_counts <- data %>%
    group_by(PRODUCT, YEAR) %>%
    summarise(TOTAL_VALUE = sum(VALUE, na.rm = TRUE)) %>%
    ungroup()
  
  # ggplot without worrying about color meaning
  p <- ggplot(year_product_counts, aes(x = YEAR, y = TOTAL_VALUE, color = PRODUCT, group = PRODUCT,
                                       text = paste("Product:", PRODUCT, "<br>Year:", YEAR, "<br>Value:", TOTAL_VALUE))) +
    geom_line(size = 0.4) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = unique(year_product_counts$YEAR)) +
    labs(
      title = "Product Values Over Years",
      x = "Year",
      y = "Total Value"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none"  # remove legend
    )
  
  # Convert to interactive Plotly plot
  ggplotly(p, tooltip = "text")
  
}
plot_regional_2030 <-
function(data){
  
  data <- data %>% 
    filter(YEAR == 2030) %>% 
    group_by(REGION, SCENARIO) %>% 
    summarise(VALUE = sum(VALUE))
  
 k <-  ggplot(data, aes(x = reorder(REGION, -VALUE), y = VALUE, fill = SCENARIO,text = paste("Region:", REGION, "<br>Scenario:", SCENARIO, "<br>Value:", VALUE))) +
    geom_col(position = "dodge") +
    scale_y_continuous(
      trans = "log10",
      labels = scales::comma
    )+
    labs(title = "Energy Supply by Region in 2030",
         x = "Region", y = "Energy Supply (EJ)") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
ggplotly(k, tooltip = "text")
}
plot_energy_2050 <-
function(data){
  
  data <- data %>% 
    filter(YEAR == 2050) %>% 
    mutate(Region = reorder(REGION, VALUE))
  
  ggplot(data, aes(x = Region, y = VALUE, fill = SCENARIO)) +
    geom_col(position = "dodge") +
    scale_y_continuous(labels = comma) +
    scale_y_continuous(
      
      labels = scales::comma
    )+
    coord_flip() +
    labs(title = "2050 Energy Supply by Region",
         x = NULL, y = "Energy Supply (EJ)") +
    theme_minimal()
  
}
plot_fig_category <-
function(data){
  
  data <- data %>%
    group_by(CATEGORY) %>%
    summarise(total_value = sum(VALUE, na.rm = TRUE), .groups = "drop")
  
  # Use Set3 palette (same as Matplotlib/Seaborn)
  sns_colors <- brewer.pal(n = length(unique(data$CATEGORY)), "Set3")
  
  fig_category <- plot_ly(
    data,
    labels = ~CATEGORY,
    values = ~total_value,
    type = "pie",
    hole = 0.7,
    marker = list(colors = sns_colors)
  ) %>%
    layout(
      title = list(text = "Total Value by Category", font = list(size = 13)),
      showlegend = TRUE,
      width = 600,
      height = 600,
      paper_bgcolor = "white",
      plot_bgcolor = "white"
    )
  
  fig_category
  
}
plot_cat_reg_value <-
function(data){
  
  # Create a pivot table: rows=REGION, columns=CATEGORY, values=VALUE
  heatmap_data1 <- data %>%
    group_by(REGION, CATEGORY) %>%
    summarise(VALUE = sum(VALUE, na.rm = TRUE)) %>%
    pivot_wider(names_from = CATEGORY, values_from = VALUE, values_fill = 0)
  
  # Convert to a matrix for the heatmap
  heatmap_matrix <- as.matrix(heatmap_data1[, -1])
  rownames(heatmap_matrix) <- heatmap_data1$REGION
  
  # Create Plotly Heatmap
  fig_heatmap <- plot_ly(
    z = heatmap_matrix,
    x = colnames(heatmap_matrix),
    y = rownames(heatmap_matrix),
    type = "heatmap",
    colorscale = "YlGnBu",
    text = round(heatmap_matrix, 2),
    texttemplate = "%{text}",
    textfont = list(color = "white"),
    hoverinfo = "text",
    hovertemplate = "<b>Region:</b> %{y}<br><b>Category:</b> %{x}<br><b>Value:</b> %{text}<extra></extra>"
  ) %>%
    layout(
      title = list(text = "Total Value by Region and Category", font = list(size = 13)),
      xaxis = list(title = "Category", tickfont = list(size = 11)),
      yaxis = list(title = "Region", tickfont = list(size = 11)),
      width = 1000,
      height = 800,
      plot_bgcolor = "white",
      paper_bgcolor = "white"
    )
  
  # Display the heatmap
  fig_heatmap
  
}

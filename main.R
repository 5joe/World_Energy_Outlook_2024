library(readr)
library(tidyverse)
library(ggplot2)
library(scales)
library(plotly)
library(RColorBrewer)


# World df
world_df <- read_csv("datasets/World Energy Outlook 2024 Free Dataset/WEO2024_AnnexA_Free_Dataset_World.csv")

View(world_df)

# Region df
region_df <- read_csv("datasets/World Energy Outlook 2024 Free Dataset/WEO2024_AnnexA_Free_Dataset_Regions.csv")
unique(region_df$YEAR)
View(region_df)




#taken 0

sns_colors <- hue_pal()(6) 

# Create the plot with ggplot2
fig_co2 <- ggplot(region_df, aes(x = REGION, fill = CATEGORY)) +
  geom_bar(position = "dodge") +  
  labs(
    title = "Count of Regions",
    x = "Region",
    y = "Total Count"
  ) +
  scale_fill_manual(values = sns_colors) +  
  theme_minimal() +  
  theme(
    plot.title = element_text(size = 13),
    axis.title.x = element_text(size = 11),
    axis.title.y = element_text(size = 11),
    axis.text.x = element_text(size = 11, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 11),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  )

print(fig_co2)

fig_co2_interactive <- ggplotly(fig_co2)
fig_co2_interactive




# Taken 1!!!

region_summary <- region_df %>% 
  group_by(REGION) %>% 
  summarise(total_value = sum(VALUE, na.rm = TRUE))
  

ggplot(region_summary, aes(x = REGION, y = total_value)) +
  geom_col(fill = "steelblue") +                           
  labs(title = "Total Value by Region",
       x = "Region",
       y = "Total Value") +
  scale_y_continuous(
        trans = "log10",
        labels = scales::comma) + 
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##Taken 1!
##Function

plot_region_summary <- function(data){
  
  data <- data %>% 
    group_by(REGION) %>% 
    summarise(total_value = sum(VALUE, na.rm = TRUE))
  
  
  p <- ggplot(data, aes(x = REGION, y = total_value, text = paste("Region:", REGION,"<br>Value:", total_value))) +
    geom_col(fill = "steelblue") +                        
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

plot_region_summary(region_df)


# Test this function from heree

install.packages("rnaturalearth")

library(rnaturalearth)
library(rnaturalearthdata)

# Get world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# Join your summary directly
world_data <- world %>%
  left_join(region_summary, by = c("name" = "REGION"))

# Plot
ggplot(world_data) +
  geom_sf(aes(fill = total_value)) +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90") +
  labs(title = "Total Value by Region") +
  theme_minimal()


## Taken 2@@
# Lets do a summary by PRODUCT
region_product_summary <- region_df %>% 
  group_by(PRODUCT) %>% 
  summarize(total_value = sum(VALUE, na.rm = TRUE))
#View(region_product_summary)
ggplot(region_product_summary, aes(x = PRODUCT, y = total_value)) +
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



## the function
plot_region_product_summary <- function(data){
  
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

plot_region_product_summary(region_df)



#this can be the other option
ggplot(region_product_summary, aes(x = PRODUCT, y = total_value)) +
  geom_point(size = 3, color = "steelblue") +
  labs(title = "Total Value by Product",
       x = "Product",
       y = "Total Value") +
  scale_y_log10() +   # optional
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))




# Taken 3### --Need to adjust the colour pallete
cat_co2_total <- region_df %>% 
  filter(CATEGORY == "CO2 total")
# lets do some plotting for some insights
# COLOURED BY CATEGORY
ggplot(region_df, aes(x = REGION)) +
  geom_bar(aes(fill = CATEGORY)) +
  labs(title = "Count of Regions", x = "Region", y = "Count") +
  scale_y_continuous(
    labels = scales::comma
  )+
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



## function 3
plot_cat_co2_total <- function(data){

    ggplot(data, aes(x = REGION)) +
      geom_bar(aes(fill = CATEGORY)) +
      labs(title = "Count of Regions", x = "Region", y = "Count") +
      scale_y_continuous(
        labels = scales::comma
      )+
      theme_minimal()+
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
}

plot_cat_co2_total(region_df)




## Taken 4$$$$$
# COLOURED BY PRODUCT -- this need a little more clarification
ggplot(region_df, aes(x = PRODUCT)) +
  geom_bar(aes(fill = CATEGORY)) +
  labs(title = "Count of Regions", x = "Region", y = "Count") +
  scale_y_continuous(
    trans = "log10",
    labels = scales::comma
  )+
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



## The facetting isnt working like I needed to
# COLOURED
ggplot(region_df, aes(x = PRODUCT)) +
  geom_bar(aes(fill = CATEGORY)) +
  labs(title = "Count of Products by Region", x = "Product", y = "Count") +
  facet_grid(REGION ~ .) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



## Need a clearer plot for products by region
ggplot(region_df, aes(x = REGION, fill = PRODUCT)) +
  geom_bar(position = "dodge") +
  labs(title = "Products by Region", x = "Region", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# Taken 5 %%%%% -- need to make this plot clearer
# Count how many of each PRODUCT per YEAR



# Summarise total VALUE per PRODUCT
product_totals <- region_df %>%
  group_by(PRODUCT) %>%
  summarise(TOTAL_VALUE = sum(VALUE, na.rm = TRUE)) %>%
  ungroup()

# Bar plot of total value per product
ggplot(product_totals, aes(x = PRODUCT, y = TOTAL_VALUE, fill = PRODUCT)) +
  geom_col() +                          # bar plot
  geom_text(aes(label = TOTAL_VALUE), vjust = -0.5) +  # add labels above bars
  labs(title = "Total Value per Product", x = "Product", y = "Total Value") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

## Lets create the functiokn for this

year_product_counts <- region_df %>%
  group_by(PRODUCT, YEAR) %>%
  summarise(TOTAL_VALUE = sum(VALUE, na.rm = TRUE)) %>%
  ungroup()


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

## the function here is TAKEN
plot_year_product_counts <- function(data){
  
  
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

plot_year_product_counts(region_df)


View(region_df)

##Takregion_df##Taken 6 ^^^^^^^ --- make this so that I can change this by the year

regional_2030 <- region_df %>% 
  filter(YEAR == 2030) %>% 
  group_by(REGION, SCENARIO) %>% 
  summarise(VALUE = sum(VALUE))

k <- ggplot(regional_2030, aes(x = reorder(REGION, -VALUE), y = VALUE, fill = SCENARIO,text = paste("Region:", REGION, "<br>Scenario:", SCENARIO, "<br>Value:", VALUE))) +
  geom_col(position = "dodge") +
  scale_y_continuous(
    trans = "log10",
    labels = scales::comma
  )+
  labs(title = "Energy Supply by Region in 2030",
       x = "Region", y = "Energy Supply (EJ)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggplotly(k, tooltip = "text")

#function
plot_regional_2030 <- function(data){
  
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

plot_regional_2030(region_df)


###???? has great potential

growth_rates <- region_df %>% 
  filter(REGION %in% c("World", "North America", "United States", "Central and South America")) %>% 
  group_by(REGION, SCENARIO) %>% 
  mutate(growth = (VALUE / lag(VALUE) - 1) * 100) %>% 
  filter(!is.na(growth))

ggplot(growth_rates, aes(x = YEAR, y = growth, color = REGION)) +
  geom_line(size = 1) +
  scale_y_continuous(
    trans = "log10",
    labels = scales::comma
  )+
  facet_wrap(~SCENARIO) +
  labs(title = "Annual Energy Supply Growth Rate",
       x = "Year", y = "Growth (%)") +
  theme_minimal()



#Scenario Divergence Over Time


divergence <- region_df %>% 
  filter(SCENARIO %in% c("Stated Policies Scenario", "Announced Pledges Scenario")) %>% 
  pivot_wider(names_from = SCENARIO, values_from = VALUE) %>% 
  mutate(divergence = `Stated Policies Scenario` - `Announced Pledges Scenario`)

ggplot(divergence, aes(x = YEAR, y = divergence, fill = REGION)) +
  geom_col(position = "dodge", size = 20) +
  labs(title = "Energy Supply Gap Between Scenarios",
       x = "Year", y = "Supply Gap (EJ)") +
  theme_minimal()+
  theme(legend.position = "none")
  
## another way that I can do this (the bars here are much more clearer)
ggplot(divergence, aes(x = YEAR, y = divergence, fill = REGION)) +
  geom_col(position = "dodge", width = 5) +   
  labs(title = "
       Energy Supply Gap Between Scenarios",
       x = "Year", y = "Supply Gap (EJ)") +
  theme_minimal() +
  theme(legend.position = "none")




## try to make this more clear
ggplot(region_df %>% filter(REGION != "World"), 
       aes(x = YEAR, y = VALUE, color = REGION)) +
  geom_line(size = 1) +
  facet_wrap(~SCENARIO) +
  labs(title = "Regional Energy Supply Trajectories",
       x = "Year", y = "Energy Supply (EJ)") +
  theme(legend.position = "bottom")



# Taken 7&&&&&&&& -- 


energy_2050 <- region_df %>% 
  filter(YEAR == 2050) %>% 
  mutate(Region = reorder(REGION, VALUE))

ggplot(energy_2050, aes(x = Region, y = VALUE, fill = SCENARIO)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = comma) +
  scale_y_continuous(
     
      labels = scales::comma
  )+
  coord_flip() +
  labs(title = "2050 Energy Supply by Region",
       x = NULL, y = "Energy Supply (EJ)") +
  theme_minimal()


plot_energy_2050 <- function(data){
  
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

plot_energy_2050(region_df)


##not a great plot

region_df %>%
  filter(REGION %in% c("World", "North America", "United States", 
                       "Central and South America")) %>%
  ggplot(aes(x = YEAR, y = VALUE, color = REGION, group = REGION)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  facet_wrap(~SCENARIO) +  
  labs(title = "Energy Supply Trends by Region (2010-2050)",
       x = "Year", 
       y = "Energy Supply (EJ)",
       color = "Region") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1))




## probably wont use this

library(ggrepel)
install.packages("ggrepel")

# Calculate growth rates
growth_data <- region_df %>%
  filter(REGION != "World") %>% 
  group_by(REGION, SCENARIO) %>%
  arrange(YEAR) %>%
  mutate(growth = (VALUE / lag(VALUE) - 1) * 100,
         label = ifelse(YEAR == 2050, 
                        paste0(REGION, "\n", round(VALUE, 1), " EJ"), NA))


ggplot(growth_data, aes(x = YEAR, y = VALUE, color = REGION)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  geom_text_repel(aes(label = label), 
                  nudge_x = 2,
                  segment.size = 0.2,
                  size = 3) +
  facet_wrap(~SCENARIO) +
  labs(title = "Regional Energy Supply with 2050 Projections",
       subtitle = "Growth rates shown in annotations",
       x = "Year", 
       y = "Energy Supply (EJ)",
       color = "Region") +
  theme_minimal() +
  theme(legend.position = "none")  



# Taken 7 &&&&&&& -- taking this
# doughnut pie chart

category_summary <- region_df %>%
  group_by(CATEGORY) %>%
  summarise(total_value = sum(VALUE, na.rm = TRUE), .groups = "drop")


sns_colors <- brewer.pal(n = length(unique(category_summary$CATEGORY)), "Set3")

# Donut chart
fig_category <- plot_ly(
  category_summary,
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
    plot_bgcolor = "white",
    legend = list(
      x = 1.1, 
      y = 0.5,  
      orientation = "v"  
    )
  )

fig_category

##functiokn built

plot_fig_category <- function(data){
  
  data <- data %>%
    group_by(CATEGORY) %>%
    summarise(total_value = sum(VALUE, na.rm = TRUE), .groups = "drop")
  
  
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

plot_fig_category(region_df)

library(tidyverse)
library(scales)


heatmap_data <- region_df %>%
  group_by(REGION, PRODUCT) %>%
  summarise(VALUE = sum(VALUE, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = PRODUCT, values_from = VALUE, values_fill = 0)

heatmap_long <- heatmap_data %>%
  pivot_longer(
    cols = -REGION,
    names_to = "PRODUCT",
    values_to = "VALUE"
  )

ggplot(heatmap_long, aes(x = PRODUCT, y = REGION, fill = VALUE)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.0f", VALUE)), size = 3) +  # Format numbers
  scale_fill_gradientn(
    colors = colorRampPalette(c("#FFFFD9", "#C7E9B4", "#7FCDBB", 
                                "#41B6C4", "#1D91C0", "#225EA8", "#0C2C84"))(100)
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 0.5, vjust = 0.5),
    axis.text.y = element_text(angle = 0),
    plot.margin = margin(0, 0, 0, 0, "cm"),
    legend.position = "right"
  ) +
  labs(x = "PRODUCT", y = "REGION", fill = "VALUE") +
  guides(fill = guide_colorbar(title = "VALUE"))



plot_prod_region_value <- function(data){
  
 
  heatmap_data <- data %>%
    group_by(REGION, PRODUCT) %>%
    summarise(VALUE = sum(VALUE, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = PRODUCT, values_from = VALUE, values_fill = 0)
  
 
  heatmap_long <- heatmap_data %>%
    pivot_longer(
      cols = -REGION,
      names_to = "PRODUCT",
      values_to = "VALUE"
    )
  

  ggplot(heatmap_long, aes(x = PRODUCT, y = REGION, fill = VALUE)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.0f", VALUE)), size = 3) +  # Format numbers
    scale_fill_gradientn(
      colors = colorRampPalette(c("#FFFFD9", "#C7E9B4", "#7FCDBB", 
                                  "#41B6C4", "#1D91C0", "#225EA8", "#0C2C84"))(100)
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 90, hjust = 0.5, vjust = 0.5),
      axis.text.y = element_text(angle = 0),
      plot.margin = margin(0, 0, 0, 0, "cm"),
      legend.position = "right"
    ) +
    labs(x = "PRODUCT", y = "REGION", fill = "VALUE") +
    guides(fill = guide_colorbar(title = "VALUE"))
  
}

plot_prod_region_value(region_df)



heatmap_data1 <- region_df %>%
  group_by(REGION, CATEGORY) %>%
  summarise(VALUE = sum(VALUE, na.rm = TRUE)) %>%
  pivot_wider(names_from = CATEGORY, values_from = VALUE, values_fill = 0)


heatmap_matrix <- as.matrix(heatmap_data1[, -1])
rownames(heatmap_matrix) <- heatmap_data1$REGION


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

fig_heatmap



plot_cat_reg_value <- function(data){
  
  heatmap_data1 <- data %>%
    group_by(REGION, CATEGORY) %>%
    summarise(VALUE = sum(VALUE, na.rm = TRUE)) %>%
    pivot_wider(names_from = CATEGORY, values_from = VALUE, values_fill = 0)
  
  heatmap_matrix <- as.matrix(heatmap_data1[, -1])
  rownames(heatmap_matrix) <- heatmap_data1$REGION
  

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
  

  fig_heatmap
  
}

plot_cat_reg_value(region_df)

dump(c("plot_region_summary", "plot_region_product_summary","plot_cat_co2_total", "plot_year_product_counts", "plot_regional_2030", "plot_energy_2050","plot_fig_category", "plot_cat_reg_value"), file = "00_scripts/scripts.R")

saveRDS(region_df, "datasets/final_df_cleaned.rds")



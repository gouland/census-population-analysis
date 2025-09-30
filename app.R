library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(leaflet)
library(sf)
library(viridis)
library(janitor)

# Load and preprocess data - CORRECTED
population_data <- read.csv("C:\\Users\\Admin\\Desktop\\my projects\\dashoard\\2019-population_census-report-per-county (1).csv") %>%
    janitor::clean_names() %>%  # Pass the data through the pipe
    mutate(
        county = str_trim(county),
        population_density = as.numeric(population_density),
        pop_change_percent = (pop_change / population_in_2009) * 100,
        sex_ratio = male_population_2019 / female_population_2019
    )

# Get Kenya spatial data (approximate coordinates for demonstration)
kenya_counties <- data.frame(
    county = unique(population_data$county),
    lat = runif(47, -4.5, 1),  # Approximate latitude range for Kenya
    lng = runif(47, 33.5, 42)  # Approximate longitude range for Kenya
)

population_data <- population_data %>%
    left_join(kenya_counties, by = "county")

# The rest of your UI and server code remains the same...
# Define UI
ui <- dashboardPage(
    dashboardHeader(title = "Kenya Population Dashboard"),
    
    dashboardSidebar(
        sidebarMenu(
            menuItem("Overview", tabName = "overview", icon = icon("globe")),
            menuItem("County Comparison", tabName = "comparison", icon = icon("chart-bar")),
            menuItem("Demographics", tabName = "demographics", icon = icon("users")),
            menuItem("Data Table", tabName = "data", icon = icon("table")),
            menuItem("About", tabName = "about", icon = icon("info"))
        ),
        
        selectInput("county_select", "Select County:", 
                    choices = unique(population_data$county),
                    selected = "Nairobi"),
        
        sliderInput("pop_range", "Population Range:",
                    min = min(population_data$total_population_2019),
                    max = max(population_data$total_population_2019),
                    value = c(min(population_data$total_population_2019), 
                              max(population_data$total_population_2019)))
    ),
    
    dashboardBody(
        tabItems(
            # Overview tab
            tabItem(tabName = "overview",
                    fluidRow(
                        valueBoxOutput("total_population"),
                        valueBoxOutput("avg_density"),
                        valueBoxOutput("total_households")
                    ),
                    fluidRow(
                        box(plotlyOutput("population_map"), width = 6),
                        box(plotlyOutput("top_counties"), width = 6)
                    ),
                    fluidRow(
                        box(plotlyOutput("density_plot"), width = 12)
                    )
            ),
            
            # Comparison tab
            tabItem(tabName = "comparison",
                    fluidRow(
                        box(plotlyOutput("scatter_plot"), width = 12)
                    ),
                    fluidRow(
                        box(plotlyOutput("change_plot"), width = 6),
                        box(plotlyOutput("household_plot"), width = 6)
                    )
            ),
            
            # Demographics tab
            tabItem(tabName = "demographics",
                    fluidRow(
                        box(plotlyOutput("gender_plot"), width = 6),
                        box(plotlyOutput("sex_ratio_plot"), width = 6)
                    ),
                    fluidRow(
                        box(plotlyOutput("intersex_plot"), width = 12)
                    )
            ),
            
            # Data table tab
            tabItem(tabName = "data",
                    fluidRow(
                        box(DT::dataTableOutput("data_table"), width = 12)
                    )
            ),
            
            # About tab
            tabItem(tabName = "about",
                    fluidRow(
                        box(
                            title = "About This Dashboard",
                            width = 12,
                            "This dashboard visualizes the 2019 Kenya Population Census data by county.",
                            br(), br(),
                            "Data includes:",
                            tags$ul(
                                tags$li("Total population and demographics"),
                                tags$li("Household statistics"),
                                tags$li("Population density and changes since 2009"),
                                tags$li("Gender distribution across counties")
                            ),
                            br(),
                            "Data source: Kenya National Bureau of Statistics (2019 Census)"
                        )
                    )
            )
        )
    )
)

# Define server logic
server <- function(input, output) {
    
    # Filtered data based on inputs
    filtered_data <- reactive({
        population_data %>%
            filter(total_population_2019 >= input$pop_range[1],
                   total_population_2019 <= input$pop_range[2])
    })
    
    selected_county_data <- reactive({
        population_data %>% filter(county == input$county_select)
    })
    
    # Value boxes
    output$total_population <- renderValueBox({
        data <- selected_county_data()
        valueBox(
            format(data$total_population_2019, big.mark = ","),
            "Total Population",
            icon = icon("users"),
            color = "blue"
        )
    })
    
    output$avg_density <- renderValueBox({
        data <- selected_county_data()
        valueBox(
            round(data$population_density, 1),
            "People per km²",
            icon = icon("map-marker"),
            color = "green"
        )
    })
    
    output$total_households <- renderValueBox({
        data <- selected_county_data()
        valueBox(
            format(data$households, big.mark = ","),
            "Households",
            icon = icon("home"),
            color = "orange"
        )
    })
    
    # Plots
    output$population_map <- renderPlotly({
        data <- filtered_data()
        
        p <- ggplot(data, aes(x = lng, y = lat, size = total_population_2019,
                              color = population_density, text = paste("County:", county,
                                                                       "<br>Population:", format(total_population_2019, big.mark = ","),
                                                                       "<br>Density:", round(population_density, 1)))) +
            geom_point(alpha = 0.7) +
            scale_size_continuous(range = c(3, 15)) +
            scale_color_viridis() +
            theme_minimal() +
            labs(title = "Population Distribution by County",
                 x = "Longitude", y = "Latitude")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$top_counties <- renderPlotly({
        data <- filtered_data() %>%
            arrange(desc(total_population_2019)) %>%
            head(10)
        
        p <- ggplot(data, aes(x = reorder(county, total_population_2019), y = total_population_2019,
                              text = paste("Population:", format(total_population_2019, big.mark = ",")))) +
            geom_bar(stat = "identity", fill = "steelblue") +
            coord_flip() +
            theme_minimal() +
            labs(title = "Top 10 Counties by Population",
                 x = "County", y = "Population")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$density_plot <- renderPlotly({
        data <- filtered_data() %>%
            arrange(desc(population_density))
        
        p <- ggplot(data, aes(x = reorder(county, population_density), y = population_density,
                              text = paste("Density:", round(population_density, 1)))) +
            geom_bar(stat = "identity", fill = "darkgreen") +
            coord_flip() +
            theme_minimal() +
            labs(title = "Population Density by County",
                 x = "County", y = "People per km²")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$scatter_plot <- renderPlotly({
        data <- filtered_data()
        
        p <- ggplot(data, aes(x = population_density, y = total_population_2019,
                              size = households, color = average_household_size,
                              text = paste("County:", county,
                                           "<br>Population:", format(total_population_2019, big.mark = ","),
                                           "<br>Density:", round(population_density, 1)))) +
            geom_point(alpha = 0.7) +
            scale_size_continuous(range = c(3, 10)) +
            scale_color_viridis() +
            theme_minimal() +
            labs(title = "Population vs Density",
                 x = "Population Density", y = "Total Population")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$change_plot <- renderPlotly({
        data <- filtered_data() %>%
            arrange(desc(pop_change_percent))
        
        p <- ggplot(data, aes(x = reorder(county, pop_change_percent), y = pop_change_percent,
                              text = paste("Change:", round(pop_change_percent, 1), "%"))) +
            geom_bar(stat = "identity", fill = "orange") +
            coord_flip() +
            theme_minimal() +
            labs(title = "Population Change since 2009 (%)",
                 x = "County", y = "Percentage Change")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$household_plot <- renderPlotly({
        data <- filtered_data()
        
        p <- ggplot(data, aes(x = average_household_size, y = total_population_2019,
                              color = county, size = households,
                              text = paste("County:", county,
                                           "<br>Avg Household Size:", average_household_size))) +
            geom_point(alpha = 0.7) +
            theme_minimal() +
            labs(title = "Household Size vs Population",
                 x = "Average Household Size", y = "Total Population")
        
        ggplotly(p, tooltip = "text") %>% hide_legend()
    })
    
    output$gender_plot <- renderPlotly({
        data <- selected_county_data() %>%
            pivot_longer(cols = c(male_population_2019, female_population_2019),
                         names_to = "gender", values_to = "count") %>%
            mutate(gender = str_replace(gender, "_population_2019", ""),
                   gender = str_to_title(gender))
        
        p <- ggplot(data, aes(x = gender, y = count, fill = gender,
                              text = paste("Count:", format(count, big.mark = ",")))) +
            geom_bar(stat = "identity") +
            scale_fill_manual(values = c("Male" = "lightblue", "Female" = "lightpink")) +
            theme_minimal() +
            labs(title = paste("Gender Distribution -", input$county_select),
                 x = "Gender", y = "Population")
        
        ggplotly(p, tooltip = "text") %>% hide_legend()
    })
    
    output$sex_ratio_plot <- renderPlotly({
        data <- filtered_data() %>%
            arrange(sex_ratio)
        
        p <- ggplot(data, aes(x = reorder(county, sex_ratio), y = sex_ratio,
                              text = paste("Ratio:", round(sex_ratio, 2)))) +
            geom_bar(stat = "identity", fill = "purple") +
            geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
            coord_flip() +
            theme_minimal() +
            labs(title = "Sex Ratio (M/F) by County",
                 x = "County", y = "Sex Ratio")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$intersex_plot <- renderPlotly({
        data <- filtered_data() %>%
            arrange(desc(intersex_population_2019))
        
        p <- ggplot(data, aes(x = reorder(county, intersex_population_2019), 
                              y = intersex_population_2019,
                              text = paste("Count:", intersex_population_2019))) +
            geom_bar(stat = "identity", fill = "darkorange") +
            coord_flip() +
            theme_minimal() +
            labs(title = "Intersex Population by County",
                 x = "County", y = "Intersex Population")
        
        ggplotly(p, tooltip = "text")
    })
    
    output$data_table <- DT::renderDataTable({
        datatable(filtered_data() %>% select(-lat, -lng),
                  options = list(pageLength = 10, scrollX = TRUE),
                  rownames = FALSE)
    })
}

# Run the application
shinyApp(ui = ui, server = server)
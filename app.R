# Andy Flores
library(tidyverse)
library(shiny)
library(DT)
library(bslib)
library(showtext)
library(leaflet)
library(sf)
library(rnaturalearth)
library(countrycode)

font_add_google("Source Sans 3", "source_sans")
showtext_auto()

# Overview text section 
overview_text = "
Data consits of 39 unique regions and 255 agriculturals items. With the the data being collected from 1961-2024. Some items are only proudced by a handful of countries in a given amount of years so plot 1 may be blank given the countries you select."
# About page text section 
about_text = " 
\tThis app was created to explore the agricultural production in the Americas from 1961-2024 measured in tonnes. Users are able to explore the data by filtering via item, date, time, and scale. Allowing users to be able to see which items and countries have increased their production the most/least. 

How to use it: 
\tUse the sidebar on the left to adjust the plots, tables, and map. Use the searchbars to find specfic items.

References:
FAO.2026.Crops and livestock products.Accessed on 1/12/2026.https://www.fao.org/faostat/en/#data/QCL.Licence: CC-BY-4.0.

Created by: Andy Flores 
"
# Notable findings text section 
findings_text = "
\tOverall, there are many things to observe within the FAOSTAT dataset. Three patterns stood out:

\t1. Brazil has had immense growth compared to other countries, especially when looking at the most produced items. Brazil has rapidly grown its production over the years. Take meat production, for example: from 1961 to 2024, Brazil grew its production by 1,268%, and maize and sugarcane show similar growth.

\t2. Of the regions I observed, Puerto Rico was one of the slowest-growing producers. Between 2000 and 2024, its production of milk, maize, and meat all declined by over 30%. This could be due to its small land area, as other small countries, such as Haiti, experienced similar drops.

\t3. The Americas were dominated by two main producers for top items over the years: the US and Brazil. While there were some exceptions among the top items, these two were consistently near the top.
"

# For the map
world_sf = ne_countries(scale = "medium", returnclass = "sf") |>
  filter(continent %in% c("North America", "South America")) |>
  select(name, adm0_a3)
# Loading data in via box link
food_data = read_csv("https://www.dropbox.com/scl/fi/3ni5qdhmvm2vtm6k1s811/Production_Crops_Livestock_E_Americas.csv?rlkey=xra8vf4cpzuhoyqlg46mys6wj&st=gb2jgwax&dl=1")

# Cleaning up data so it is suitable for data viz
food_data = food_data |> 
  select(Area, Item, Element, Unit,  
         matches("^Y[0-9]{4}$")) |> 
  filter(Element == "Production" & Unit == "t") |>
  pivot_longer(matches("^Y[0-9]{4}$"),
               names_to = "Year", values_to = "Value") |>
  mutate(Year = as.integer(sub("Y", "", Year))) 


ui = navbarPage(
  title = "Agricultural Item Production in the Americas", 
  theme = bs_theme(
    base_font = font_google("Source Sans 3"),
    bootswatch = "brite",
    primary = "#486038",
    secondary = "#8fa37e"
  ), 
  # Overview tab
  nav_panel("|Overview|",
            titlePanel("Overview"),
            textOutput("overview_txt"), 
            tags$style("#overview_txt { white-space: pre-wrap; font-size: 20px;}")), 
  # Data explorer tab
  tabPanel("|Data Explorer|", 
    titlePanel("Data Explorer"), 
    sidebarLayout(
      # input section 
      sidebarPanel(
        # Country Select Box
        selectizeInput("countries", "Countries/Regions:",
                       choices = sort(unique(food_data$Area)),
                       selected = c("Brazil", "Argentina", "United States of America", "Mexico"),
                       multiple = TRUE,
                       options = list(maxItems = 6, placeholder = "Pick up to 6")),
          # Item select box
         selectInput("item", 
                     "Item",
                     choices = sort(unique(food_data$Item))),
        # Year range select box
        sliderInput("year", "Year Range", 
                    min = min(food_data$Year), max = max(food_data$Year), 
                    value = c(2005, 2024), step = 1),
        # Log Transformation Switch
        radioButtons("scale", "Scale", choices = c("Log", "Raw"))
      ),
      mainPanel(
        # Main Panel outputs
        plotOutput("lineplot"),
        textOutput("line_summary"),
        tags$style("#line_summmary { white-space: pre-wrap; font-size: 15px;}"),
        plotOutput("item_distriubtion"),
        textOutput("dist_summary"),
        leafletOutput("map"), 
        tags$style("#map { border: 2px solid black; }"),
        tags$style("#dist_summmary { white-space: pre-wrap; font-size: 15px;}"),
        DTOutput("country_summary_table"),
        DTOutput("item_summary_table")
      )
    )
  ),
  nav_panel("|Results and Findings|",
            titlePanel("Results and Findings"),
            textOutput("findings_txt"), 
            tags$style("#findings_txt { white-space: pre-wrap; font-size: 20px;}")),
  nav_panel("|About the Project|", 
            titlePanel("About the Project"),
            textOutput("about_txt"), 
            tags$style("#about_txt { white-space: pre-wrap; font-size: 20px;}")
  )
)

server = function(input, output) {
  # *** OVERVIEW START *** 
  output$overview_txt = renderText({overview_text})
  # *** OVERVIEW END ***
  
  # *** DATA EXPLORER START ***
  # Data for distribution plot
  country_mean = reactive({
    item_distribution = food_data |> 
      filter(Item == input$item,
             Year >= input$year[1], # filtering based on inputs
             Year <= input$year[2],
             !is.na(Value)) |>
      group_by(Area) |>
      summarise(mean_production = mean(Value)) |>
      mutate(mean_production = case_when(
        input$scale == "Log" ~ log(mean_production), #transformation based on scale
        input$scale == "Raw" ~ mean_production
        )
      )
  })
  # Data for lineplot
  item_line_data = reactive({
    item_data = food_data |>
      filter(Item == input$item, 
             Area %in% input$countries, #filtering based on inputs
             Year >= input$year[1],
             Year <= input$year[2], 
             !is.na(Value))
      })
    # creating an interactive summary table that shows the mean, total, and 
    # peak year of the selected item for every country in the dataset
    country_summary_table = reactive({
      item_distribution = food_data |> 
        filter(Item == input$item,
               Year >= input$year[1], # filtering based on inputs
               Year <= input$year[2], 
               !is.na(Value)) |>
        group_by(Area) |>
        summarise(`Mean production (tonnes)` = round(mean(Value)),
                  `Total Production (tonnes)` = round(sum(Value)), 
                  `Peak Year` = Year[which.max(Value)])
      })
    # interactive summary table displaying the mean production and standard deviation
    # of the selected item over the selected time frame given a countrys total
    # production for that item > 0
    item_summary_table = reactive({
      item_summary = food_data |> 
        filter(Year >= input$year[1], # filtering based on inputs
               Year <= input$year[2],
               Value > 0) |> 
        group_by(Item) |> 
        summarise(`Median Production (tonnes)` = median(Value), 
                  `25th Percentile (tonnes)` = quantile(Value, 0.25),
                  `75th Percentile (tonnes)` = quantile(Value, 0.75),
                  `IQR (tonnes)` = IQR(Value)) |>
        arrange(desc(`Median Production (tonnes)`))
    })
    
  #Creation of distribution histogram
  output$item_distriubtion = renderPlot({
    temp1 = country_mean()
    x_labs = case_when(
      input$scale == "Log" ~ paste(input$item, " (Log Tonnes)"),
      input$scale == "Raw" ~ paste(input$item, " (Tonnes)") 
    )
    ggplot(data = temp1, aes(x = mean_production)) + 
      geom_histogram(bins = 8, fill = "#486038", color = "black") + 
      labs(title = paste("Distribution of Mean", input$item), 
           subtitle = paste("Amoungst All Countries in the Americas ( From", input$year[1], "to", input$year[2], ")"),
           x = x_labs, 
           y = "Count") +
      theme_minimal() + 
      scale_y_continuous(breaks = scales::breaks_width(1),
                         expand = expansion(mult = c(0, 0.25))) + 
      theme(
        text = element_text(family = "source_sans", size = 10, face = "bold"),
        plot.title = element_text(family = "source_sans", size = 15, face = "bold"),
        panel.border = element_rect(color = "black", linewidth = 1),
        plot.background = element_rect(color = "black", linewidth = 1.5),
        plot.margin = margin(12, 12, 12, 12)
      )
  })
  # Distribution table summary 
  output$dist_summary = renderText({
    temp = country_mean()
    range = range(temp$mean_production)
    units = if(input$scale == "Log") {
      "log tonnes"
    } else {
      "tonnes"
    }
    paste0(nrow(temp), " regions produced ", tolower(input$item), " over ", input$year[1], " and " ,
           format(round(input$year[2], 1), big.format = ","), ". The largest average was ", format(round(range[2], 1), big.mark = ","), 
           " and the lowest was ", format(round(range[1], 1), big.mark = 1), ". The median country averaged ", 
           format(round(median(temp$mean_production), 1), big.mark = ","),
           " ", units, " versus the mean of ", format(round(mean(temp$mean_production), 1), big.mark = ","), ". ")
  })
  # Map 
  output$map = renderLeaflet({ 
    temp = country_mean() |> 
      mutate(iso = countrycode(Area, "country.name", "iso3c")) |>
      filter(!is.na(iso))
    temp = left_join(world_sf, temp, by = c("adm0_a3" = "iso"))
    pal = colorNumeric("Greens", domain = temp$mean_production, na.color = "grey")
    leaflet(temp) |>
      setView(lng = -80, lat = 10, zoom = 2) |>
      addPolygons(fillColor = ~pal(mean_production), fillOpacity = 0.85,
                  color = "white", weight = 1,
                  label = ~paste0(name, ": ", round(mean_production)))
  })
  # Line plot 
  output$lineplot = renderPlot({
    temp2 = item_line_data() |>
      mutate(Value = case_when(
      input$scale == "Log" ~ log(Value), #mutation done based on scale chosen 
      input$scale == "Raw" ~ Value))
    ggplot(data = temp2, aes(x = Year, y = Value, color = Area, linetype = Area)) + 
      geom_line(linewidth = 1.25) + 
      labs(title = paste("Changes in Production of", input$item, "from", input$year[1], "to",  input$year[2]),
           y = case_when(
             input$scale == "Log" ~ "Log Tonnes",
             input$scale == "Raw" ~ "Tonnes"
           ),
           x = "Year") +
      theme_minimal() +  
      theme(
        text = element_text(family = "source_sans", size = 10, face = "bold"),
        plot.title = element_text(family = "source_sans", size = 15, face = "bold"),
        panel.border = element_rect(color = "black", linewidth = 1),
        plot.background = element_rect(color = "black", linewidth = 1.5),
        plot.margin = margin(12, 12, 12, 12)
      ) + 
      scale_color_manual(values = c("#000080", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"))
  })
  # Line plot dynamic summary
  output$line_summary = renderText({ 
    temp3 = item_line_data()
    req(nrow(temp3) > 0)
    growth = temp3 |> group_by(Area) |> filter(n() > 1) |> # calculating the growth of each country selected given the item selected
      summarise(start = Value[which.min(Year)],
                end   = Value[which.max(Year)],
                .groups = "drop") |>
      filter(start > 0) |>
      mutate(pct = (end - start) / start * 100) |> arrange(desc(pct))
    peak = temp3 |> group_by(Year) |> 
      summarise(Total = sum(Value, na.rm = T)) |> arrange(desc(Total)) |> head(n = 1) # calculating the peak production year of item
    worst = temp3 |> group_by(Year) |> 
      summarise(Total = sum(Value, na.rm = T)) |> arrange(Total) |> head(n = 1) # calculating the worst production year of item
    paste0(
      "\t From ", input$year[1], " to ", input$year[2], ", ",
      growth$Area[1], " grew the most (", round(growth$pct[1]), "%), and ",
      growth$Area[nrow(growth)], " grew the least (", round(growth$pct[nrow(growth)]), "%). 
      Combined production peaked in ", peak$Year, " at ",
      format(round(peak$Total), big.mark = ","), " tonnes, and was at its lowest in ", worst$Year, " at ",  
      format(round(worst$Total), big.mark = ","), " tonnes."
    )
    })
  # interactive table for country summary table
  output$country_summary_table = renderDT({
    datatable(country_summary_table(), rownames = F) |> 
      formatRound(c("Mean production (tonnes)", 
                    "Total Production (tonnes)", 
                    "Peak Year"), 
                  digits = 0, mark = ",")
  })
  # interactive table for item summary table
  output$item_summary_table = renderDT({
    datatable(item_summary_table(), rownames = F) |> 
      formatRound(c("Median Production (tonnes)",
                    "25th Percentile (tonnes)",
                    "75th Percentile (tonnes)",
                    "IQR (tonnes)"), 
                  digits = 0, mark = ",")
  })
  # *** DATA EXPLORER END ***
  
  # *** FINDINGS TAB START ***
  output$findings_txt = renderText({findings_text})
  # *** FINDINGS TAB END ***
  
  # *** ABOUT THE PROJECT TAB START ***
  output$about_txt = renderText({about_text})
  # *** ABOUT THE PROJECT TAB END ***
}

# Run the application 
shinyApp(ui = ui, server = server)

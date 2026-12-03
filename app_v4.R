library(dplyr)
library(tidyverse)
library(ggplot2)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(sf)
library(shiny)
library(bslib)
library(bsicons)

tmax <- rast("data/tmax.tiff")
tmin <- rast("data/tmin.tiff")
rhmax <- rast("data/rhmax.tiff")
rhmin <- rast("data/rhmin.tiff")
ws <- rast("data/ws.tiff")

tmax45 <- rast("data/tmax45.tiff")
tmin45 <- rast("data/tmin45.tiff")
rhmax45 <- rast("data/rhmax45.tiff")
rhmin45 <- rast("data/rhmin45.tiff")
ews45 <- rast("data/ews45.tiff")
nws45 <- rast("data/nws45.tiff")

tmax85 <- rast("data/tmax85.tiff")
tmin85 <- rast("data/tmin85.tiff")
rhmax85 <- rast("data/rhmax85.tiff")
rhmin85 <- rast("data/rhmin85.tiff")
ews85 <- rast("data/ews85.tiff")
nws85 <- rast("data/nws85.tiff")

map_pallet <- c("gray70", "olivedrab3")
map_legend <- c("not suitable", "suitable")
counties_vect <- vect("data/nc_counties.shp")


# Define UI ----
ui <- page_fluid(
  page_navbar(
    title = "NC Prescribed Burn Suitability v.4",
    navbar_options = navbar_options(bg = "#0062cc", underline = TRUE),
    nav_panel(title = "Map", card(
      layout_sidebar(
        sidebar = sidebar(
          card(
            card_header("Select a Date"),
            dateInput(
              inputId = "date_select",
              label = NULL,
              value = "2025-01-01",
              min = "2025-01-01",
              max = "2025-12-31"
            )
          ),
          
          card(
            card_header(
              "Select a Climate Scenario",
              tooltip(
                bsicons::bs_icon("question-circle"),
                tags$p(
                  "RCP 4.5: a medium pathway of greenhouse gas emmissions. Assumes climate protection measures are being taken."
                ),
                tags$p(
                  "RCP 8.5: an extreme pathway of greenhouse gas emmisions. Assumes carbon usage increase."
                ),
                placement = "right"
              )
            ),
            radioButtons(
              inputId = "climate_input",
              label = NULL,
              choices = list(
                "Current" = 1,
                "RCP 4.5" = 2,
                "RCP 8.5" = 3
              ),
              selected = 1
            )
          )
        ),
        "Map of North Carolina",
        plotOutput(outputId = "ggplot"),
        value_box(
          textOutput(outputId = "perc_suit"),
          title = "Burn Suitability",
          showcase = bsicons::bs_icon("fire")
        )
      )
    )),
    
    nav_panel(
      title = "History",
      tags$h3("A short history of fire in the Southeastern United States"),
      tags$p(
        "The longleaf pine ecosystems of the southeastern United States have had a long history of fire shaping the landscape and biodiversity of the region. Indigenous Americans have been setting fire to the land for over 12,000 years before present (Fowler & Konopik, 2007) cultivating the open canopy forests to promote biodiverse game habitat and clear agricultural fields (MacCleery, 2023-2024). These practices were often recorded by early European settlers circa 1500 such as the chroniclers of the Hernando de Soto expedition of 1539 who describe expansive agricultural fields and easy to travel, open, parklike forests. This era was definitively characterized by low intensity brush fires from either Indigenous Americans or lightning strikes."
      ),
      tags$p(
        "Over time, as Indigenous American populations declined and European settlers prospered, fire was used in a more industrial manner: high intensity fires were used to completely clear forests for timber operations during the late 1800s. This destroyed much of the open-canopy longleaf pine savannas characteristic to the region. As you move forward in history, a difference in land use correlates with a difference in fire regime. From the 1890s to 1980s the U.S. Forest Service began promoting a fire suppression movement the prevent the destructive forces of fire."
      ),
      tags$p(
        "It was during this period of heavy fire suppression that the sun-loving open canopy forests converted into shade tolerant, closed canopy oak-hickory forests. As the shade-tolerant species replaced the sun-loving, a positive feedback loop was established resulting in a process known as mesophication: the increase in shade alters the understory conditions into moist and cool microclimates which actively prevent fires (Nowacki & Abrams, 2008)."
      )
    ),  
    
    
    nav_panel(title = "Burn Parameters",
              tags$h3("What determines when you can burn?"),
              tags$p("There are many nuances decisions that factor into the viability of conducting a prescription burn, however these four factors provide a broad guide into that decision. "),
              tags$ul(
                tags$li("Season"),
                tags$ul(
                  tags$li(
                    "Dormant-season burn treatments occur after autumn leaf-fall and before the start of spring green-up (between January 31–April 5)"
                  ),
                  tags$ul(tags$li("Prescribed for the reduction of biomass.")),
                  tags$li(
                    "Growing-season burn treatments occur during the spring green-up period before complete overstory leaf-out (between April 18–24)"
                  ),
                  tags$ul(
                    tags$li(
                      "Prescribed to promote biodiversity, it provides a strong disturbance that stimulates reproduction."
                    )
                  )
                )
              ),
              
      tags$ul(tags$li("Temperature"), tags$ul(
        tags$li("Dormant-season burn: 60°F"),
        tags$li("Growing-season burn: 80°F")
      )),
      tags$ul(tags$li("Humidity"), tags$ul(
        tags$li("Preferred range 30 - 55%"),
        tags$li("The daily minimum humidity occurs when temperature peaks")
      )),
      tags$ul(tags$li("Wind"), tags$ul(
        tags$li("This parameter has the most nuance and depends on more individual factors that can only be calculated in person."),
        tags$li("In stand winds of 1 to 3 miles per hour, measured at eye level (wind surface speed)"),
        tags$ul(
          tags$li("Well maintained open longleaf pine stands or other open stands, multiply surface wind speeds by 0.5"
                  ),
          tags$li("More dense stands with minimal understory (those burned every 1-4 years), multiply surface wind speeds by 0.3"
                  ),
          tags$li("Dense stands with a dense understory, multiply surface wind speeds by 0.1")
        )
      ))
    ), 
    
    
    nav_panel(
      title = "References",
      tags$p(
        "Farlow, L., Pricope, N., & Rother, M.T. (2023). First North Carolina Prescribed Fire Needs Assessment.",
        tags$em("UNCW."),
        tags$a("10.13140/RG.2.2.24547.53286", href = "https://doi.org/10.13140/RG.2.2.24547.53286")
      ),
      tags$p(
        "Fowler, C., & Konopik, E. (2007). The History of Fire in the Southern United States.",
        tags$em("Human Ecology Review, 14"),
        "(2), 165-176.",
        tags$a("https://www.jstor.org/stable/24707703", href = "https://doi.org/10.1071/WF19198")
      ),
      tags$p(
        "Kupfer, J.A., Terando, A.J., Gao, P., Teske, C., & Hiers, J.K. (2020). Climate change projected to reduce prescribed burning opportunities in south-eastern United States.",
        tags$em("International Journal of Wildland Fire, 29"),
        "(9), 764-778.",
        tags$a("10.1071/WF19198", href = "https://www.jstor.org/stable/24707703")
      ),
      tags$p(
        "Kupfer, J.A., Lackstrom, K., Grego, J.M., Dow, K., Terando, A.J., & Hiers, J.K. (2022). Prescribed fire in longleaf pine ecosystems: fire managers' perspectives on priorities, constraints, and future prospects.",
        tags$em("Fire Ecology, 18"),
        "(27).",
        tags$a(href = "https://doi.org/10.1186/s42408-022-00151-6", "10.1186/s42408-022-00151-6")
      ),
      tags$p(
        "North Carolina Prescribed Burning Act, N.C. Gen. Stat. § 106-965",
        tags$em("et seq."),
        "(2026).",
        tags$a(
          "https://www.ncleg.gov/enactedlegislation/statutes/pdf/byarticle/chapter_106/article_80.pdf",
          href = "https://www.ncleg.gov/enactedlegislation/statutes/pdf/byarticle/chapter_106/article_80.pdf")
      ),
      tags$p(
        "Nowacki, G. J., & Abrams, M. D. (2008). The Demise of Fire and “Mesophication” of Forests in the Eastern United States.",
        tags$em("BioScience, 58"),
        "(2), 123–138.",
        tags$a("10.1641/B580207", href = "https://doi.org/10.1641/B580207")
      ),
      tags$p(
        "Regulation of Open Fires, N.C. Gen. Stat. § 106-940",
        tags$em("et seq."),
        "(2026).",
        tags$a(
          "https://www.ncleg.gov/enactedlegislation/statutes/pdf/byarticle/chapter_106/article_78",
          href = "https://www.ncleg.gov/enactedlegislation/statutes/pdf/byarticle/chapter_106/article_78"
        )
      ),
      tags$p(
        "Waldrop T.A., & Goodrick, S.L. (2018). Introduction to prescribed fires in the southern ecosystems (Science Update SRS-054). U.S. Department of Agriculture Forest Service, Forest Service, Southern Region."
      ),
      tags$p("Vaughan, M.C., Hagan, D.L., Bridges, W.C., Barrett, K., Norman, S., Coates, T.A., & Klein, R. (2022). Effects of burn season on fire-excluded plant communities in the southern Appalachian Mountains, USA.",
        tags$em("Forest Ecology and Management,"),
          "516.",
        tags$a("https://doi.org/10.1016/j.foreco.2022.120244", href = "https://doi.org/10.1016/j.foreco.2022.120244")
        )
      )
    )
  )

# Run the app ----
shinyApp(ui = ui, server = server)

# Define server logic ----
server <- function(input, output, session) {
  
  climate_data <- reactive({
    
    if (input$climate_input == "1") {
      
      list(
        tmax = tmax,
        tmin = tmin,
        rhmax = rhmax,
        rhmin = rhmin,
        ws = ws
      )
      
    } else if (input$climate_input == "2") {
      
      list(
        tmax = tmax45,
        tmin = tmin45,
        rhmax = rhmax45,
        rhmin = rhmin45,
        ws = nws45
      )
      
    } else if (input$climate_input == "3") {
      
      list(
        tmax = tmax85,
        tmin = tmin85,
        rhmax = rhmax85,
        rhmin = rhmin85,
        ws = nws85
      )
    }
  })
  
  selected_data <- reactive({
    
    date_name <- as.character(input$date_select)
    
    clim <- climate_data()
    
    p_tmax <- clim$tmax[[date_name]]
    p_tmin   <- clim$tmin[[date_name]]
    p_rhmax <- clim$rhmax[[date_name]]
    p_rhmin <- clim$rhmin[[date_name]]
    p_ws <- clim$ws[[date_name]]
    
    temp_ok <-
      (p_tmax >= 273.15) &
      (p_tmin <= 288.706)
    
    rh_ok <-
      (p_rhmax >= 30) &
      (p_rhmin <= 55)
    
    wind_ok <-
      (p_ws >= 1) &
      (p_ws <= 3)
    
    suitable <-
      temp_ok &
      rh_ok &
      wind_ok
    
    suitable
  })
  
  output$ggplot <- renderPlot({
    plot(selected_data(),
         main = as.character(input$date_select),
         col = map_pallet,
         type = "classes",
         levels = map_legend,
         mar = c(3.1, 3.1, 2.1, 7.3)
         )
    
    plot(counties_vect, add = TRUE)
    
  })
  
  perc_suit <- reactive({
    
    tval <- freq(selected_data(), value = 1)
    
    ((tval$count/2014405) * 100) %>% round(3)
  })
  
  output$perc_suit <- renderText({
    paste(perc_suit(), "%")
  })
  
}

# Run the app ----
shinyApp(ui = ui, server = server)

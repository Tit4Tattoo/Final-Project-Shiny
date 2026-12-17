#Final Shiny


library(shiny)
library(tidyverse)
library(ggplot2)
library(bslib)


thematic::thematic_on()


ui <- fluidPage(

    titlePanel("Suicide in the US"),

    h5("In this app you can filter the suicide dataset by year, and independent varaiable. All variables have been adjusted for population (aka: x is the denisity of the listed variable in each observation), and observations are each US State and DC. Note: 2020 is missing"),
 
    input_dark_mode(id = "mode"), 
    
      sliderInput(
            inputId = "year",
            label = "Year",
            min = 2010,
            max = 2023,
            value = c(2010, 2023)
      ),

      
      
      selectInput( 
        "var", 
        "Select variable below:", 
        choices=c("Population Density" = "pop_den", 
                  "Income" = "income", 
                  "Financial Stress" = "f_stress",
                  "Average Hours Worked per person" = "hr_worker",
                  "Never Married" = "nvm",
                  "Married" = "m",
                  "Separated" = "s",
                  "Widowed" = "w",
                  "Divorced"="d",
                  "Homeless"="hl",
                  "Married Family"="mf",
                  "Married Family w/ Kids"="mf_k",
                  "Male Head of House (no spouse)"="mh",
                  "Male Household w/ Kids"="mh_k",
                  "Female Head of House (no spouse)"="fh",
                  "Female Head of House w/ Kids"=" fh_k",
                  "Living Alone"="la",
                  "Cohabitation"="co",
                  "Enrolled in School"="school",
                  "Did Not Move"="stay",
                  "Moved from the same County"="move_sc",
                  "Moved from the same State"="move_ss",
                  "Moved from a different State"="moved_ds",
                  "Moved from Abroad"="moved_a",
                  "Commuting in a Carpool"="car_w",
                  "Commuting in a Car Alone"="car_a",
                  "Commuting by Public Transportation"="pt",
                  "Commuting by Bicycle"="by",
                  "Walking to work"="walk",
                  "Other transportation"="other_t",
                  "Work From Home"="wfh",
                  "Utilities"="NAICS_221",
                  "Grocery and convenience retailers"="NAICS_4451",
                  "Specialty food retailers"="NAICS_4452",
                  "Beer, wine, and liquor retailers"="NAICS_4453",
                  "Health and personal care retailers"="NAICS_4561",
                  "Gasoline stations"="NAICS17_447",
                  "Jewelry, luggage, and leather goods stores"="NAICS17_4483",
                  "Sporting goods, hobby, and musical instrument stores"="NAICS17_4511",
                  "Book retailers and news dealers"="NAICS_4592",
                  "Florists"="NAICS_4531",
                  "Urban transit systems"=" NAICS_4851",
                  "Interurban and rural bus transportation"="NAICS_4852",
                  "School and employee bus transportation"="NAICS_4854",
                  "Charter bus industry"="NAICS_4855",
                  "Motion picture and video industries"="NAICS_5121",
                  "Sound recording industries"="NAICS_5122",
                  "Radio and television broadcasting"="NAICS17_5151",
                  "Banks and other Financial Institutions"="NAICS_5221",
                  "Insurance carriers"="NAICS_5241",
                  "Lessors of real estate"="NAICS_5311",
                  "Employment services"="NAICS_5613",
                  "Waste collection"="NAICS_5621",
                  "Offices of physicians"="NAICS_6211",
                  "Offices of other health practitioners"="NAICS_6213",
                  "Outpatient care centers"="NAICS_6214",
                  "Medical and diagnostic laboratories"="NAICS_6215",
                  "Home health care services"="NAICS_6216",
                  "Other ambulatory health care services"="NAICS_6219",
                  "General medical and surgical hospitals"="NAICS_6221",
                  "Psychiatric and substance abuse hospitals"="NAICS_6222",
                  "Specialty Medical Care"="NAICS_6223",
                  "Nursing care facilities"="NAICS_6231",
                  "Residential intellectual and developmental disability services"="NAICS_6232",
                  "Continuing care retirement communities and assisted living"="NAICS_6233",
                  "Other residential care facilities"="NAICS_6239",
                  "Community food and housing, and emergency"="NAICS_6242",
                  "Vocational rehabilitation services"="NAICS_6243",
                  "Child care services"="NAICS_6244",
                  "Performing arts companies"="NAICS_7111",
                  "Spectator sports"="NAICS_7112",
                  "Amusement parks and arcades"="NAICS_7131",
                  "Gambling industries"="NAICS_7132",
                  "Other amusement and recreation industries"="NAICS_7139",
                  "Traveler accommodation"="NAICS_7211",
                  "Rooming and boarding houses, dormitories"="NAICS_7213",
                  "Special food services"="NAICS_7223",
                  "Drinking places (alcoholic beverages)"="NAICS_7224",
                  "Personal care services"="NAICS_8121",
                  "Death care services"="NAICS_8122",
                  "Religious organizations"="NAICS_8131",
                  "Social advocacy organizations"="NAICS_8133",
                  "Civic and social organizations"="NAICS_8134",
                  "Business, professional, labor, political org"="NAICS_8139",
                  "Art dealers"="NAICS_45992",
                  "Veterinary services"="NAICS_54194",
                  "Full-service restaurants"="NAICS07_7221",
                  "Used merchandise retailers"="NAICS_4595",
                  "Average Temperature"="avg_temp",
                  "Avg PM2.5"="avg_pm"
                  ),
        selected = "income"
      ),
    

    
    selectInput( 
      "y", 
      "Defalt Y", 
      choices=c("Death by Suicide" = "su_death"),
      selected = "su_death"),


    textOutput("mode"),
    
       mainPanel(
          plotOutput("olsplot"),
          textOutput("value")
          )
)
    


server <- function(input, output) {
  total2<-read_csv("SI Master Data total2 copy.csv")
  
  output$mode <- renderText({
    paste("You are in", input$mode, "mode.")
  })


  filter_data<- reactive(
    total2 %>%
      filter(year %in% input$year)
  )


    
  output$olsplot <- renderPlot({
   ggplot(data= filter_data(), aes_string(x = input$var, y = input$y)) +
      geom_point( color = "Blue", size = 0.5) +
      geom_smooth(method = "lm") +
      labs(x = NULL, y = "suicidality") +
      theme_minimal()
  })

} 
# Run the application 
shinyApp(ui = ui, server = server)

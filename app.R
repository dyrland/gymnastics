library(shiny)
library(tidyverse)
library(ggplot2)
library(ggbeeswarm)
library(plotly)
library(shinythemes)
library(bslib)
library(ggprism)
library(DT)
library(readxl)

sprintf(9.5, fmt = "%.3f")

path <- "Gymnastics Database.xlsx"

#today!

raw <- path |> 
  excel_sheets() |> 
  # set_names() |> 
  map(read_excel, path = path) |> 
  list_rbind() |> 
  fill(1:6) |> 
  mutate(Meet = factor(Meet, levels = unique(Meet), ordered = TRUE))

dat <- raw |> 
  group_by(Meet, Gymnast) |> 
  mutate(Gym = if_else(grepl("Stateline", Gym, ignore.case = TRUE),
                       "Stateline Blazers", Gym),
         #level.gym = paste(Level, Gym),
         `All Around` = sum(Vault + Bars + Beam + Floor, na.rm = TRUE)
  ) |> 
  ungroup() |> 
  arrange(Date) |> 
  pivot_longer(cols = c(Vault, Bars, Beam, Floor, `All Around`),
               names_to = "Event",
               values_to = "Score") |> 
  mutate(date.label = paste(month(Date, label = TRUE), day(Date)),
         Date = factor(Date,
                       labels = unique(date.label),
                       ordered = TRUE),
         Event = factor(Event, levels = c("Vault", "Bars", "Beam", "Floor",
                                          "All Around"))
  ) |> 
  group_by(Gymnast, Event) |> 
  mutate(PR = case_when(
              Score == max(Score) & !duplicated(Score) ~ Score,
              .default = NA_real_)
  ) |> 
  ungroup()

best.dat <- raw |> 
  group_by(Gymnast) |> 
  summarize(bars  = sum(Bars, na.rm = TRUE),
            beam  = sum(Beam, na.rm = TRUE),
            floor = sum(Floor, na.rm = TRUE),
            vault = sum(Vault, na.rm = TRUE),
            best.event.num = which.max(c(bars, beam, floor, vault)),
            best.event = case_when(
              best.event.num == 1 ~ "Bars",
              best.event.num == 2 ~ "Beam",
              best.event.num == 3 ~ "Floor", 
              best.event.num == 4 ~ "Vault")
  ) |> 
  ungroup()

most.improved.dat <- raw |> 
  group_by(Gymnast) |> 
  mutate(row = row_number(),
         #3 - 1, 4-2, 5-2, 
         midrow = round(max(row) / 2)
  ) |> 
  reframe(bars1  = mean(Bars [row <= midrow]),
            bars2  = mean(Bars [row >  midrow]),
            beam1  = mean(Beam [row <= midrow]),
            beam2  = mean(Beam [row >  midrow]),
            floor1 = mean(Floor[row <= midrow]),
            floor2 = mean(Floor[row >  midrow]),
            vault1 = mean(Vault[row <= midrow]),
            vault2 = mean(Vault[row >  midrow]),
            bars.dif  = bars2  - bars1,
            beam.dif  = beam2  - beam1,
            floor.dif = floor2 - floor1,
            vault.dif = vault2 - vault1,
            most.impr.num = which.max(c(bars.dif, beam.dif, floor.dif, vault.dif)),
            impr.event = case_when(
              most.impr.num == 1 ~ "Bars",
              most.impr.num == 2 ~ "Beam",
              most.impr.num == 3 ~ "Floor", 
              most.impr.num == 4 ~ "Vault")
  )

event.pr.dat <- dat |> 
  filter(Event %in% "All Around") |> 
  group_by(Gymnast) |> 
  filter(Score == max(Score))

      

dat2 <- raw |> 
  mutate(Gym = if_else(grepl("Stateline", Gym, ignore.case = TRUE),
                       "Stateline Blazers", Gym),
         `All Around` = rowSums(across(where(is.numeric)), na.rm = TRUE)
  ) |> 
  select(Gymnast, Gym, Level, Division, Meet, Date, Vault, Bars, Beam, Floor, 
         `All Around`)



ui <- page_navbar(
  title = "Some Gymnastics Data",
  window_title = "Dyrland's Gymnastics Visualization",
  theme = bs_theme(version = 5, bootswatch = "pulse"),
  navbar_options = navbar_options(class = "bg-primary", theme = "dark"),
  navset_tab(
    nav_panel(title = "Meet",
      titlePanel("Meet Level Data"),
   

    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("meet",
                    "Meet:",
                    choices = levels(dat$Meet),
                    selected = last(levels(dat$Meet)),
                    selectize = TRUE
        ),
        
        uiOutput("ui.filter.by.level"),
        
        uiOutput("ui.highlight.by.gym")
        
        # selectInput("highlight.gym",
        #             "Highlight by Gym:",
        #             choices = c(Choose = '', gym.choice),
        #             multiple = FALSE,
        #             selectize = TRUE
        # )
      ),
                     
        mainPanel(
           plotlyOutput("meetPlot", height = "450px"),
           br(),
           DTOutput("meetTable")
           #h3("Eventually I will put a table here.")
        )
    )
    ),
    
    nav_panel(title = "Gymnast",
      titlePanel("Gymnast level data over time (red circle indiactes PR)"),
      
      selectInput("gymnast",
                  "Gymnast",
                  c(Choose = "", sort(unique(dat$Gymnast[
                    dat$Gym == "Stateline Blazers"])))
      ),
      
      fluidRow(
        column(4,
          plotlyOutput("vault")
        ),
        column(4,
          plotlyOutput("bars")
        ),
        column(4,
          plotlyOutput("beam")
        )
      ),
      
      fluidRow(
        column(4,
          plotlyOutput("floor")
        ),
        column(4,
          plotlyOutput("allaround")
        ),
        column(4,
          #plotlyOutput("sd")
          #verbatimTextOutput("bests")
          br(),
          h3(htmlOutput("best.event")),
          br(),
          h3(htmlOutput("mi.event")),
          br(),
          h3(htmlOutput("best.meet"))
        )
      )
    ),
    
    nav_panel(
      title = "Choices",
        titlePanel("Design Choices"),
          fluidPage(
            column(width = 8, offset = 2,
              
              p("It's pithy, but data is hard, and design is hard. I feel like
                I owe a few words describing my choices. Maybe you agree with
                how I laid this out, and , maybe you don't. You might have your
                own opinions. But at least you'll see what I was trying to do."),
              br(),
              p("My foremost goal was to use publicly available data, to see how
              the Stateline Blazer Gymansts improve over time (tab 2) and how 
              the Blazers compare to other Gyms (tab 1). The tricky part is to make 
              comparisons between gymnasts within a gym hard -- I don't need 
              anyone comparing themselves to their teammates. Thus, some features or data,
              like highlight gymnast or gymnast division, are unavailable on purpose."),
              br(),
              p("The next choice was at what level to display the data. Boxplots
              are cool, but if you've never taken an Intro to Stats class (and
              why would you?) they can be confusing. Heck, they can be confusing
              to me, and I've taken many stats classes. I feel like a ''beeswarm''
              graph -- which put the dots horizontally per score, so you get some
              sense of density and medians, even if you aren't concsiousely thinking
              about it. You also get a nice sense of spread. I thought about allowing
              Gyms to be removed, but decided that too much choice was bad. 
              Finally, I tried to up the dot size so it was decent on desktop and 
              mobile, a balance that is always tricky. This works best on desktop
              but is not overwhelming on mobile (hopefully)."),
              br(),
              p("I also didn't include heats/sessions that my gymnast was not 
              partcipating in. The data is publicly available, but I still have to
              transcribe it in Excel and upload it. If you'd like your gymanst
              and peers uploaded, let me know. I can send you the required 
              formatting and you can send me the data, which I will upload."),
              br(),
              p("Well, thanks for reading. I hope you find this app enjoyable. -Dyrland")
            ))
    ),
    
    nav_panel(
      title = "Data",
      titlePanel("Sources and Submissions"),
      fluidPage(
        column(width = 8, offset = 2,
               
               p("All Data comes from https://results.scorecatonline.com/, 
               https://meetscoresonline.com/, or hand recorded at a meet."),
               br(),
               p("I have to hand input all of this in excel. I only input for the
               specific heat that my daughter is in. All mistakes are mine."),
               br(),
               p("Got Data? Want data added? Find me, get my email address, and 
               email me the data! Should have Name (case-sensitive),
               Gym, Level, Division (if available), Meet, Date, and individual
               Event Scores. I calculate the All Around.")
        )
      )
    )
  )
)

server <- function(input, output) {
  
  output$ui.filter.by.level <- renderUI({
    selectInput("filter", 
              "Filter by Level:",
              choices = dat |> 
                          filter(Meet == input$meet) |> 
                          pull(Level) |> 
                          unique() |> 
                          sort(),
              multiple = TRUE,
              selectize = TRUE,
              selected = dat |> 
                          filter(Meet == input$meet) |> 
                          pull(Level) |> 
                          unique() |> 
                          sort()
    )
  })
  
  gym.choice <- reactive({unique(c("Stateline Blazers",
                         sort(unique(dat |> 
                                       filter(Meet == input$meet) |> 
                                       pull(Gym)
                                     ))
  ))})
  
  output$ui.highlight.by.gym <- renderUI({
    selectInput("highlight.gym",
                "Highlight by Gym:",
                choices = c(Choose = '', gym.choice()),
                multiple = FALSE,
                selectize = TRUE
    )
  })
  

    output$meetPlot <- renderPlotly({
      

      d <- highlight_key(dat |> 
        filter(!Event %in% c("All Around")) |> 
        filter(Meet == input$meet) |>
        filter(Level %in% input$filter) |> 
        mutate(key = Gym %in% input$highlight.gym),
        ~Gym)
      plot <- ggplot(d,
                  aes(x = Event, y = Score,
                   color = Level,
                   text = paste("Score:", sprintf("%.3f", Score)),
                   hex = Gymnast, rug = Gym)
               ) +
        geom_beeswarm(cex = 2.5) +
        labs(title = str_glue("{comp} Scores",
                              comp = input$meet)
        ) +
        theme_prism(palette = "purple_passion") +
        theme(panel.grid.major = element_line(color = "#DAB1DA")) +
        scale_y_continuous(breaks = seq(0, 10, .5)) 
      
      
      # if(input$color == "Meet"){
      #   plot <- plot + guides(color = "none") +
      #     scale_color_manual(values = "black")
      #   
      # }
      
     plot2 <- ggplotly(plot,
               tooltip = c("text", "hex", "rug")) |> 
        config(displayModeBar = FALSE)
      
      highlight(plot2,
                on = NULL, off = NULL,
                persistent = TRUE,
                defaultValues = input$highlight.gym)
        
    })
    
    output$meetTable <- renderDT({
      datatable(
        dat2 |> 
          filter(Meet == input$meet) |>
          filter(Level %in% input$filter),
        extensions = "Buttons",
        options = list(
          columnDefs = list(
                        list(
                          visible=FALSE, targets=c(4, 5, 6))),
          dom = 'lfrtBip',
          #this might need to be turned to layout
          buttons = c('copy', 'csv', 'excel', 'pdf', 'print')
        ),
      ) |> 
        formatRound(c(7:11), 3)
      
    },
    server = FALSE)
    
    output$bars <- renderPlotly({
      req(input$gymnast)
      
      plot2 <- dat |>
        filter(Gymnast == input$gymnast) |>
        filter(Event == "Bars") |>
        ggplot(aes(x = Date, y = Score, 
                   text = paste0("</br>Score: ", sprintf("%.3f", Score),
                                 "</br>Date: ",
                                 Date, "</br>Meet: ", Meet))) + 
        geom_line(aes(group = Gymnast)) +
        geom_point() +
        geom_point(aes(y = PR),
                   shape = 1, size = 15, color = "red") +
        theme_prism(palette = "purple_passion") +
        scale_y_continuous(limits = c(7.5, 10)) 

      ggplotly(plot2 + 
                 labs(title =
                        str_glue("Bars (PR: {num})",
                                 num = sprintf("%.3f", 
                                               max(plot2@data$PR, na.rm = TRUE))
                        )
                 ),
               tooltip = c("text")) |> 
        config(displayModeBar = FALSE) |> 
        style(hoverinfo = "none", traces = 2)
    })
    
    output$beam <- renderPlotly({
      req(input$gymnast)
      
      plot2 <- dat |>
        filter(Gymnast == input$gymnast) |>
        filter(Event == "Beam") |>
        ggplot(aes(x = Date, y = Score, 
                   text = paste0("</br>Score: ", sprintf("%.3f", Score),
                                 "</br>Date: ",
                                 Date, "</br>Meet: ", Meet))) + 
        geom_line(aes(group = Gymnast)) +
        geom_point() +
        geom_point(aes(y = PR),
                   shape = 1, size = 15, color = "red") +
        theme_prism(palette = "purple_passion") +
        labs(title = "Beam") +
        scale_y_continuous(limits = c(7.5, 10))
      
      ggplotly(plot2 + 
                 labs(title =
                        str_glue("Beam (PR: {num})",
                                 num = sprintf("%.3f", 
                                               max(plot2@data$PR, na.rm = TRUE))
                        )
                 ),
               tooltip = c("text")) |> 
        config(displayModeBar = FALSE) |> 
        style(hoverinfo = "none", traces = 2)
    })
    
    output$floor <- renderPlotly({
      req(input$gymnast)
      
      plot2 <- dat |>
        filter(Gymnast == input$gymnast) |>
        filter(Event == "Floor") |>
        ggplot(aes(x = Date, y = Score, 
                   text = paste0("</br>Score: ", sprintf("%.3f", Score),
                                 "</br>Date: ",
                                 Date, "</br>Meet: ", Meet))) + 
        geom_line(aes(group = Gymnast)) +
        geom_point() +
        geom_point(aes(y = PR),
                   shape = 1, size = 15, color = "red") +
        theme_prism(palette = "purple_passion") +
        scale_y_continuous(limits = c(7.5, 10))
      
      ggplotly(plot2 + 
                 labs(title =
                        str_glue("Floor (PR: {num})",
                                 num = sprintf("%.3f", 
                                               max(plot2@data$PR, na.rm = TRUE))
                        )
                 ),
               tooltip = c("text")) |> 
        config(displayModeBar = FALSE) |> 
        style(hoverinfo = "none", traces = 2)
    })
    
    output$vault <- renderPlotly({
      req(input$gymnast)
      
      plot2 <- dat |>
        filter(Gymnast == input$gymnast) |>
        filter(Event == "Vault") |>
        ggplot(aes(x = Date, y = Score, 
                   text = paste0("</br>Score: ", sprintf("%.3f", Score),
                                 "</br>Date: ",
                                 Date, "</br>Meet: ", Meet))) + 
        geom_line(aes(group = Gymnast)) +
        geom_point() +
        geom_point(aes(y = PR),
                   shape = 1, size = 15, color = "red") +
        theme_prism(palette = "purple_passion") +
        scale_y_continuous(limits = c(7.5, 10))
      
      ggplotly(plot2 + 
                 labs(title =
                        str_glue("Vault (PR: {num})",
                                 num = sprintf("%.3f", 
                                               max(plot2@data$PR, na.rm = TRUE))
                        )
                 ),
               tooltip = c("text")) |> 
        config(displayModeBar = FALSE) |> 
        style(hoverinfo = "none", traces = 2)
    })
    
    output$allaround <- renderPlotly({
      req(input$gymnast)
      
      plot2 <- dat |>
        filter(Gymnast == input$gymnast) |>
        filter(Event == "All Around") |>
        ggplot(aes(x = Date, y = Score,  
                   text = paste0("</br>Score: ", sprintf("%.3f", Score),
                                 "</br>Date: ",
                                 Date, "</br>Meet: ", Meet))) + 
        geom_line(aes(group = Gymnast)) +
        geom_point() +
        geom_point(aes(y = PR),
                   shape = 1, size = 15, color = "red") +
        theme_prism(palette = "purple_passion") +
        scale_y_continuous(limits = c(30, 40))
      
      ggplotly(plot2 + 
                 labs(title =
                        str_glue("All Around (PR: {num})",
                                 num = sprintf("%.3f", 
                                               max(plot2@data$PR, na.rm = TRUE))
                        )
                 ),
               tooltip = c("text")) |> 
        config(displayModeBar = FALSE) |> 
      style(hoverinfo = "none", traces = 2)
        
    })
    
    output$best.event <- renderText({
      str_glue("{gymnast}'s Best Event is <b>{best.event}</b>.",
               gymnast = word(input$gymnast, 1),
               best.event = best.dat$best.event[
                 best.dat$Gymnast == input$gymnast]
      )
    })
    
    output$mi.event <- renderText({
      str_glue("{gymnast}'s Most Improved Event is <b>{most.imp}</b>.",
               gymnast = word(input$gymnast, 1),
               most.imp = most.improved.dat$impr.event[
                 most.improved.dat$Gymnast == input$gymnast]
      )
    })
    
    output$best.meet <- renderText({
      str_glue("{gymnast}'s Best Meet was <b>{best.meet}</b>.",
               gymnast = word(input$gymnast, 1),
               best.meet = event.pr.dat$Meet[
                 event.pr.dat$Gymnast == input$gymnast]
      )
    })
}

shinyApp(ui = ui, server = server)

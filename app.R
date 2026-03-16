# 1. choose a set of policies, and then based on the AMCE from the experiment, find out what the level of support for the particular bundles is.
# 2. how the size of an electoral coalition could increase by changing different policies in the bundle
# 3. what proportion of supporters of different parties have the same combination of policy proposals they chose etc.


library(shiny)
library(shinyjs)
library(bslib)
library(dplyr)
library(purrr)
library(tidyr)
library(DT)
load("levs.rda")
make_preds <- function(d, f, b, v){
  dat <- d
  dat$conjoint_rating <- 5
  X <- model.matrix(f, dat)
  pred <- c(X %*% b)
  se <- c(sqrt(diag(X %*% v %*% t(X))))
  out <- data.frame(Support = pred, se = se) %>%
    mutate(lwr_95 = pred - 1.96*se, upr_95 = pred + 1.96*se) %>%
    mutate(lwr_95 = ifelse(lwr_95 < 0, 0, lwr_95),
           upr_95 = ifelse(upr_95 > 100, 100, upr_95))
  out <- bind_cols(dat %>% select(-c("health", "crime", "immigration", "transport", "work",
                                     "energy", "education", "defence", "housing")),
                   out)
  out
}

make_preds_only <- function(d, f, b, ...){
  dat <- d
  dat$conjoint_rating <- 5
  X <- model.matrix(f, dat)
  mean(c(X %*% b), na.rm=TRUE)
}



ui <- fluidPage(
  useShinyjs(),
  tags$head(
    tags$style(HTML("
      /* Wrap text for all cells in the datatable */
      .dataTables_wrapper .dataTable td {
        white-space: normal !important;
      }"))),
  tags$style(HTML("
    .flex-row {
      display: flex;
      align-items: flex-start;
      gap: 20px; /* optional spacing */
    }
    .box {
      width: 200px;
      border: 1px solid black;
      padding: 10px;
    }
  ")),
  titlePanel(
    fluidRow(
      column(6, "Conjoint Analysis Web App"), 
      column(6, "Logo Here", align="right"), #img(height=50, align="right", src="mic_logo.png")),
  )), 
  sidebarLayout(
    sidebarPanel(
      h3("Input Controls"),
      # Add input controls here as needed
      tags$div(style = "display: inline-block; width: 49%;", tags$h4("Bundle 1")),
      tags$div(style = "display: inline-block; width: 49%;", class="compare", tags$h4("Bundle 2")),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("health", "Health Policy Choice", choices = levs$health, selected = levs$health[1])
      ),
      tags$div(style = "display: inline-block; width: 49%", class="compare",
               selectInput("health2", label = "Health Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("immigration", "Immigration Policy Choice", choices = levs$immigration, selected = levs$immigration[1])
      ),
      tags$div(style = "display: inline-block; width: 49%", class="compare",
               selectInput("immigration2", "Immigration Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("energy", "Energy Policy Choice", choices = levs$energy, selected = levs$energy[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("energy2", "Energy Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("education", "Education Policy Choice", choices = levs$education, selected = levs$education[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("education2", "Education Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("work", "Work Policy Choice", choices = levs$work, selected = levs$work[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("work2", "Work Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("transport", "Transport Policy Choice", choices = levs$transport, selected = levs$transport[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("transport2", "Transport Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("housing", "Housing Policy Choice", choices = levs$housing, selected = levs$housing[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("housing2", "Housing Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("crime", "Crime Policy Choice", choices = levs$crime, selected = levs$crime[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("crime2", "Crime Policy Choice", choices = NULL)
      )),
      tags$div(class="flex-row",
      tags$div(style = "display: inline-block; width: 49%;",
               selectInput("defence", "Defence Policy Choice", choices = levs$defence, selected = levs$defence[1])
      ),
      tags$div(style = "display: inline-block; width: 49%;", class="compare",
               selectInput("defence2", "Defence Policy Choice", choices = NULL)
      )),
      actionButton("compare", "Show Bundle Comparisons"),
      selectInput("subgrp", "Sub-groups",
                   choices = c("All" = "full", "Gender" = "gender",
                               "Education" = "degree", "Age" = "age_grouped",
                               "2024 Vote Choice" = "ge2024_5",
                               "Urban/rural" = "urbanrural",
                               "Own Home" = "ownhome", 
                               "Finances" = "finances", 
                               "Biggest Issue: Health" = "issue_health", 
                               "Biggest Issue: Immigration" = "issue_immigration", 
                               "Biggest Issue: Work" = "issue_work", 
                               "Biggest Iussue: Energy" = "issue_energy", 
                               "Biggest Issue: Housing" = "issue_housing", 
                               "Biggest Issue: Crime" = "issue_crime",
                               "Biggest Issue: Education" = "issue_education", 
                               "Biggest Issue: Defense" = "issue_defence",
                               "Biggest Issue: Transportation" = "issue_transport"),
                   selected = "full", selectize=TRUE),
       # actionButton("browse", "Browse")
    ),

    navset_card_underline(
      nav_panel("Policy Bundles",     
          tagList(p("The results below show the predicted suopport that a policy bundle with these particular properties would have based on the survey-weighted model predicting support on the 0-100 scale."),
          # Output elements to display results
          tableOutput("summary"),
          plotOutput("plot"))
    ), 
    nav_panel("Individual Policies", 
              tagList(
                # 1) Strong, specific CSS (works for BS3 + BS5/bslib)
                tags$head(tags$style(HTML("
    .inline-input { display:inline-block; vertical-align:top; margin-right:12px; }
    .inline-row { white-space: nowrap; }           /* keep on one line */
    /* hit both possible wrappers that Shiny uses */
    .inline-input > .shiny-input-container,
    .inline-input > .form-group,
    .inline-input > div.form-group {
      display: inline-block !important;
      width: auto !important;
      max-width: none !important;
    }
  "))),
                
                p("Explanation"),
                
                # 2) Wrap both inputs in a single inline row
                div(class = "inline-row",
                    div(class = "inline-input",
                        selectInput(
                          "chosen_policy", "Choose a Policy Domain",
                          choices = c(
                            "Health"="health","Immigration"="immigration","Work"="work",
                            "Energy"="energy","Housing"="housing","Crime"="crime",
                            "Education"="education","Defence"="defence","Transportation"="transport"
                          ),
                          width = "350px"    # optional, stabilizes layout
                        )
                    ),
                    div(class = "inline-input",
                        radioButtons(
                          "grp_by", "Group Display By",
                          choices = c("Policy Issue"="policy", "Sub-Group"="subgrp"),
                          inline = TRUE
                        )
                    )
                ),
                plotOutput("policy_plot")
              )
    )
  )
)
)

server <- function(input, output, session) {
  library(shinyjs)
  library(scales)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(patchwork)
  library(DT)
  library(survey)
  library(purrr)
  library(stringr)
  runjs("$('.compare').css('visibility', 'hidden');")
  popularity_cutoff <- 56
  ## show histogram or not
  show_hist <- FALSE
  # observeEvent(input$browse, {
  #   browser()
  # })
  load("app_data.rda")


  visible <- reactiveVal(FALSE)

  observeEvent(input$compare, {
    if (visible()) {
      updateActionButton(session, "compare", label = "Show Comparison Bundle")
      updateSelectInput(session, "health2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "immigration2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "transport2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "work2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "energy2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "education2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "housing2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "crime2", choices=c("— Select —" = "___none___"), selected="___none___")
      updateSelectInput(session, "defence2", choices=c("— Select —" = "___none___"), selected="___none___")
      runjs("$('.compare').css('visibility', 'hidden');")
      visible(FALSE)
    } else {
      runjs("$('.compare').css('visibility', 'visible');")
      updateActionButton(session, "compare", label = "Hide Comparison Bundle")
      updateSelectInput(session, "health2", choices=levs$health, selected=input$health)
      updateSelectInput(session, "immigration2", choices=levs$immigration, selected=input$immigration)
      updateSelectInput(session, "transport2", choices=levs$transport, selected=input$transport)
      updateSelectInput(session, "work2", choices=levs$work, selected=input$work)
      updateSelectInput(session, "energy2", choices=levs$energy, selected=input$energy)
      updateSelectInput(session, "education2", choices=levs$education, selected=input$education)
      updateSelectInput(session, "housing2", choices=levs$housing, selected=input$housing)
      updateSelectInput(session, "crime2", choices=levs$crime, selected=input$crime)
      updateSelectInput(session, "defence2", choices=levs$defence, selected=input$defence)
      visible(TRUE)
    }
  })
  newdata <- reactive({
    clean <- function(x) if (x == "___none___" || is.null(x)) NA else x
    l1 <- list(
      health = factor(c(clean(input$health)), levels=levs$health),
      immigration = factor(c(clean(input$immigration)), levels=levs$immigration),
      transport = factor(c(clean(input$transport)), levels=levs$transport),
      work = factor(c(clean(input$work)), levels=levs$work),
      education = factor(c(clean(input$education)), levels=levs$education),
      energy = factor(c(clean(input$energy)), levels=levs$energy),
      housing = factor(c(clean(input$housing)), levels=levs$housing),
      defence = factor(c(clean(input$defence)), levels=levs$defence),
      crime = factor(c(clean(input$crime)), levels=levs$crime),
      Bundle = "Bundle 1"
    )
    l2 <- list(
      health = factor(c(clean(input$health2)), levels=levs$health),
      immigration = factor(c(clean(input$immigration2)), levels=levs$immigration),
      transport = factor(c(clean(input$transport2)), levels=levs$transport),
      work = factor(c(clean(input$work2)), levels=levs$work),
      education = factor(c(clean(input$education2)), levels=levs$education),
      energy = factor(c(clean(input$energy2)), levels=levs$energy),
      housing = factor(c(clean(input$housing2)), levels=levs$housing),
      defence = factor(c(clean(input$defence2)), levels=levs$defence),
      crime = factor(c(clean(input$crime2)), levels=levs$crime),
      Bundle = "Bundle 2"
    )

    if(input$subgrp != "full"){
      l1[[input$subgrp]] <- factor(sg_levs[[input$subgrp]], levels=sg_levs[[input$subgrp]])
      l2[[input$subgrp]] <- factor(sg_levs[[input$subgrp]], levels=sg_levs[[input$subgrp]])
    }
    d1 <- do.call(data.frame, l1)
    d2 <- do.call(data.frame, l2)
    d <- rbind(d1, d2)
    d <- na.omit(d)
    d
  })
  
  sup <- reactive({
    new <- newdata()
    new <- na.omit(new)
    if(nrow(new) > 0){
      make_preds(new, res[[input$subgrp]]$form, res[[input$subgrp]]$b, res[[input$subgrp]]$v)
    }else{
      NULL
    }
  })

  output$policy_plot <- renderPlot({
    req(input$chosen_policy, input$grp_by)
    tmp <- policy_dats %>% 
      filter(chosen_policy == !!input$chosen_policy & subgrp == !!input$subgrp) %>% 
      mutate(lvl = str_wrap(lvl, width=25), 
             lvl = as.factor(lvl), 
             lvl = reorder(lvl, preds, mean), 
             popular = ifelse(preds > popularity_cutoff, 1, NA))
    if(input$subgrp == "full"){
      ggplot(tmp, aes(x=preds, y=lvl)) + 
        geom_bar(stat="identity") +
        geom_point(aes(x=preds*popular + .75), show.legend = FALSE) +
        theme_minimal() + 
        labs(x="Predicted Policy Rating", 
             y="") +
        scale_x_continuous(limits = c(0,65))
      
    }else{
      if(input$grp_by == "policy"){
        ggplot(tmp, aes(x=preds, y=lvl, fill = grp)) + 
          geom_bar(stat="identity", position = position_dodge(width=.75)) +
          geom_point(aes(x=preds*popular+.75), position = position_dodge(width=.75), show.legend = FALSE) +
          theme_minimal() + 
          labs(x="Predicted Policy Rating", 
               y="", fill="Sub-group") + 
          theme(legend.position = "top") + 
          scale_x_continuous(limits = c(0,65))
      }else{
        ggplot(tmp, aes(x=preds, y=grp, fill = lvl)) + 
          geom_bar(stat="identity", position = position_dodge(width=.75)) +
          geom_point(aes(x=preds*popular + .75), position = position_dodge(width=.75), show.legend=FALSE) +
          theme_minimal() + 
          labs(x="Predicted Policy Rating", 
               y="", fill="Policy") + 
          theme(legend.position = "top") + 
          scale_x_continuous(limits = c(0,65))
      }
  }
})
  
  
  output$summary <- renderTable({
    req(sup())
    rnms <- NULL
    if(any(sg_levs_map %in% names(sup()))){
      rnms <- sg_levs_map[sg_levs_map %in% names(sup())]
    } 
    tmp <- sup() %>% select(-c("se", "lwr_95", "upr_95", "conjoint_rating")) %>%
      pivot_wider(names_from = "Bundle", values_from = "Support")
    if(!is.null(rnms)){
      tmp <- tmp %>% rename(!!!rnms)
    }
    tmp
  })
  subgrps <- names(res)
  output$plot <- renderPlot({
    if(isTruthy(sup())){
      tmp <- sup() %>% 
        mutate(popular = ifelse(Support > popularity_cutoff, "Popular Bundle", NA))
      if(!any(subgrps %in% names(sup()))){
        g <- ggplot(tmp, aes(y = Support, x=Bundle, xmin=lwr_95, xmax=upr_95, fill=Bundle)) 
        if(any(tmp$popular %in% "Popular Bundle")){
          g <- g + geom_bar(aes(color=popular), stat="identity", show.legend = FALSE, linewidth=1.25) +
            scale_color_manual(values=c("#4daf4a"), na.value = "transparent")
        }else{
          g <- g + geom_bar(stat="identity", show.legend = FALSE)
        }
        g <- g +   
          scale_y_continuous(limits=c(0,100))+
          theme_minimal() +
          labs(y="Support for Policy Bundle (0-100)", x="") +
          coord_flip()
      }else{
        g <- ggplot(tmp, aes(y=Support, x = !!sym(input$subgrp), fill=Bundle, xmin=lwr_95, xmax=upr_95)) 
        if(any(tmp$popular %in% "Popular Bundle")){
          g <- g + geom_bar(aes(color=popular), stat="identity", position="dodge", show.legend = FALSE, linewidth=1.25) +
            scale_color_manual(values=c("#4daf4a"), na.value = "transparent")
        }else{
          g <- g + geom_bar(stat="identity", position="dodge")
        }
        g <- g +
          scale_y_continuous(limits=c(0,100)) +
          theme_minimal() +
          theme(legend.position="bottom") +
          labs(y="Support for Policy Bundle (0-100)", x="") +
          coord_flip()
      }
      g + guides(color=guide_legend(title=""))
    }
  })
}

shinyApp(ui, server)



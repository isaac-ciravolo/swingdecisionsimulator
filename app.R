library(shiny)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)


# GLOBAL DATA PROCESSING
df <- read_csv("savant_data.csv", show_col_types = FALSE)

# Coordinate to Zone Converter
assign_statcast_zones <- function(data) {
  
  # Ensure the dataset actually has plate coordinates before running
  if(!all(c("plate_x", "plate_z") %in% names(data))) {
    return(data)
  }
  
  # Map coords to statcast 39 zones
  data %>%
    mutate(
      px = as.numeric(plate_x),
      pz = as.numeric(plate_z),
      
      zone = case_when(
        # HEART (1-9)
        px >= -0.558 & px <= -0.186 & pz >= 2.722 & pz <= 3.166 ~ 1,
        px > -0.186 & px < 0.186 & pz >= 2.722 & pz <= 3.166 ~ 2,
        px >= 0.186 & px <= 0.558 & pz >= 2.722 & pz <= 3.166 ~ 3,
        
        px >= -0.558 & px <= -0.186 & pz >= 2.278 & pz < 2.722 ~ 4,
        px > -0.186 & px < 0.186 & pz >= 2.278 & pz < 2.722 ~ 5,
        px >= 0.186 & px <= 0.558 & pz >= 2.278 & pz < 2.722 ~ 6,
        
        px >= -0.558 & px <= -0.186 & pz >= 1.833 & pz < 2.278 ~ 7,
        px > -0.186 & px < 0.186 & pz >= 1.833 & pz < 2.278 ~ 8,
        px >= 0.186 & px <= 0.558 & pz >= 1.833 & pz < 2.278 ~ 9,
        
        # SHADOW (11-19)
        px >= -1.108 & px < -0.558 & pz >= 3.166 & pz <= 3.833 ~ 11,
        px >= -0.558 & px <= 0.558 & pz > 3.166 & pz <= 3.833 ~ 12,
        px > 0.558 & px <= 1.108 & pz >= 3.166 & pz <= 3.833 ~ 13,
        
        px >= -1.108 & px < -0.558 & pz >= 1.833 & pz < 3.166 ~ 14,
        px > 0.558 & px <= 1.108 & pz >= 1.833 & pz < 3.166 ~ 16,
        
        px >= -1.108 & px < -0.558 & pz >= 1.166 & pz < 1.833 ~ 17,
        px >= -0.558 & px <= 0.558 & pz >= 1.166 & pz < 1.833 ~ 18,
        px > 0.558 & px <= 1.108 & pz >= 1.166 & pz < 1.833 ~ 19,
        
        # CHASE (21-29)
        px >= -1.666 & px < -1.108 & pz >= 3.833 & pz <= 4.500 ~ 21,
        px >= -1.108 & px <= 1.108 & pz > 3.833 & pz <= 4.500 ~ 22,
        px > 1.108 & px <= 1.666 & pz >= 3.833 & pz <= 4.500 ~ 23,
        
        px >= -1.666 & px < -1.108 & pz >= 1.166 & pz < 3.833 ~ 24,
        px > 1.108 & px <= 1.666 & pz >= 1.166 & pz < 3.833 ~ 26,
        
        px >= -1.666 & px < -1.108 & pz >= 0.500 & pz < 1.166 ~ 27,
        px >= -1.108 & px <= 1.108 & pz >= 0.500 & pz < 1.166 ~ 28,
        px > 1.108 & px <= 1.666 & pz >= 0.500 & pz < 1.166 ~ 29,
        
        # WASTE (31-39)
        px < -1.666 & pz > 4.500 ~ 31,
        px >= -1.666 & px <= 1.666 & pz > 4.500 ~ 32,
        px > 1.666 & pz > 4.500 ~ 33,
        
        px < -1.666 & pz >= 0.500 & pz <= 4.500 ~ 34,
        px > 1.666 & pz >= 0.500 & pz <= 4.500 ~ 36,
        
        px < -1.666 & pz < 0.500 ~ 37,
        px >= -1.666 & px <= 1.666 & pz < 0.500 ~ 38,
        px > 1.666 & pz < 0.500 ~ 39,
        
        # Default fallback
        TRUE ~ NA_real_
      )
    ) %>%
    select(-px, -pz)
}

# apply coord converter
df <- assign_statcast_zones(df)

# expected wOBA Function
expect_woba <- function(data){
  
  pitch_avgs <- data %>%
    filter(!is.na(woba_value) & woba_value != 0) %>%
    group_by(pitch_type) %>%
    summarize(avg_woba_pitch = mean(woba_value, na.rm = TRUE), .groups="drop")
  
  zone_avgs <- data %>%
    filter(!is.na(woba_value) & woba_value != 0) %>%
    group_by(zone) %>%
    summarize(avg_woba_zone = mean(woba_value, na.rm = TRUE), .groups="drop")
  
  data %>%
    left_join(pitch_avgs, by="pitch_type") %>%
    left_join(zone_avgs, by="zone") %>%
    mutate(
      blended_expected_woba = (avg_woba_pitch + avg_woba_zone)/2,
      woba_value = ifelse(is.na(woba_value) | woba_value == 0, blended_expected_woba, woba_value)
    ) %>%
    select(-avg_woba_pitch,-avg_woba_zone,-blended_expected_woba)
}

df <- expect_woba(df)

# create strike zone
build_statcast_grid <- function() {
  
  # Helper to generate standard rectangle polygons
  make_rect <- function(z, reg, x1, x2, y1, y2, xl, yl) {
    data.frame(
      zone = z, region = reg,
      x = c(x1, x1, x2, x2), y = c(y1, y2, y2, y1),
      x_label = xl, y_label = yl
    )
  }
  
  # Helper to generate 'L-Shape' wrapping polygons
  make_L <- function(z, reg, p_x, p_y, xl, yl) {
    data.frame(
      zone = z, region = reg,
      x = p_x, y = p_y,
      x_label = xl, y_label = yl
    )
  }
  
  zones <- list()
  
  # Heart (1-9)
  zones[[1]] <- make_rect(1, "Heart", -1.5, -0.5, 0.5, 1.5, -1, 1)
  zones[[2]] <- make_rect(2, "Heart", -0.5, 0.5, 0.5, 1.5, 0, 1)
  zones[[3]] <- make_rect(3, "Heart", 0.5, 1.5, 0.5, 1.5, 1, 1)
  zones[[4]] <- make_rect(4, "Heart", -1.5, -0.5, -0.5, 0.5, -1, 0)
  zones[[5]] <- make_rect(5, "Heart", -0.5, 0.5, -0.5, 0.5, 0, 0)
  zones[[6]] <- make_rect(6, "Heart", 0.5, 1.5, -0.5, 0.5, 1, 0)
  zones[[7]] <- make_rect(7, "Heart", -1.5, -0.5, -1.5, -0.5, -1, -1)
  zones[[8]] <- make_rect(8, "Heart", -0.5, 0.5, -1.5, -0.5, 0, -1)
  zones[[9]] <- make_rect(9, "Heart", 0.5, 1.5, -1.5, -0.5, 1, -1)
  
  # Middle cross sections (Straight rectangles)
  zones[[10]] <- make_rect(12, "Shadow", -0.5, 0.5, 1.5, 2.5, 0, 2)
  zones[[11]] <- make_rect(22, "Chase", -0.5, 0.5, 2.5, 3.5, 0, 3)
  zones[[12]] <- make_rect(32, "Waste", -0.5, 0.5, 3.5, 4.5, 0, 4)
  zones[[13]] <- make_rect(18, "Shadow", -0.5, 0.5, -2.5, -1.5, 0, -2)
  zones[[14]] <- make_rect(28, "Chase", -0.5, 0.5, -3.5, -2.5, 0, -3)
  zones[[15]] <- make_rect(38, "Waste", -0.5, 0.5, -4.5, -3.5, 0, -4)
  zones[[16]] <- make_rect(14, "Shadow", -2.5, -1.5, -0.5, 0.5, -2, 0)
  zones[[17]] <- make_rect(24, "Chase", -3.5, -2.5, -0.5, 0.5, -3, 0)
  zones[[18]] <- make_rect(34, "Waste", -4.5, -3.5, -0.5, 0.5, -4, 0)
  zones[[19]] <- make_rect(16, "Shadow", 1.5, 2.5, -0.5, 0.5, 2, 0)
  zones[[20]] <- make_rect(26, "Chase", 2.5, 3.5, -0.5, 0.5, 3, 0)
  zones[[21]] <- make_rect(36, "Waste", 3.5, 4.5, -0.5, 0.5, 4, 0)
  
  # L-Shapes Top-Left
  zones[[22]] <- make_L(11, "Shadow", c(-2.5, -2.5, -0.5, -0.5, -1.5, -1.5), c(0.5, 2.5, 2.5, 1.5, 1.5, 0.5), -2, 2)
  zones[[23]] <- make_L(21, "Chase",  c(-3.5, -3.5, -0.5, -0.5, -2.5, -2.5), c(0.5, 3.5, 3.5, 2.5, 2.5, 0.5), -3, 3)
  zones[[24]] <- make_L(31, "Waste",  c(-4.5, -4.5, -0.5, -0.5, -3.5, -3.5), c(0.5, 4.5, 4.5, 3.5, 3.5, 0.5), -4, 4)
  
  # L-Shapes Top-Right
  zones[[25]] <- make_L(13, "Shadow", c(2.5, 2.5, 0.5, 0.5, 1.5, 1.5), c(0.5, 2.5, 2.5, 1.5, 1.5, 0.5), 2, 2)
  zones[[26]] <- make_L(23, "Chase",  c(3.5, 3.5, 0.5, 0.5, 2.5, 2.5), c(0.5, 3.5, 3.5, 2.5, 2.5, 0.5), 3, 3)
  zones[[27]] <- make_L(33, "Waste",  c(4.5, 4.5, 0.5, 0.5, 3.5, 3.5), c(0.5, 4.5, 4.5, 3.5, 3.5, 0.5), 4, 4)
  
  # L-Shapes Bottom-Right
  zones[[28]] <- make_L(19, "Shadow", c(2.5, 2.5, 0.5, 0.5, 1.5, 1.5), c(-0.5, -2.5, -2.5, -1.5, -1.5, -0.5), 2, -2)
  zones[[29]] <- make_L(29, "Chase",  c(3.5, 3.5, 0.5, 0.5, 2.5, 2.5), c(-0.5, -3.5, -3.5, -2.5, -2.5, -0.5), 3, -3)
  zones[[30]] <- make_L(39, "Waste",  c(4.5, 4.5, 0.5, 0.5, 3.5, 3.5), c(-0.5, -4.5, -4.5, -3.5, -3.5, -0.5), 4, -4)
  
  # L-Shapes Bottom-Left
  zones[[31]] <- make_L(17, "Shadow", c(-2.5, -2.5, -0.5, -0.5, -1.5, -1.5), c(-0.5, -2.5, -2.5, -1.5, -1.5, -0.5), -2, -2)
  zones[[32]] <- make_L(27, "Chase",  c(-3.5, -3.5, -0.5, -0.5, -2.5, -2.5), c(-0.5, -3.5, -3.5, -2.5, -2.5, -0.5), -3, -3)
  zones[[33]] <- make_L(37, "Waste",  c(-4.5, -4.5, -0.5, -0.5, -3.5, -3.5), c(-0.5, -4.5, -4.5, -3.5, -3.5, -0.5), -4, -4)
  
  grid <- dplyr::bind_rows(zones)
  grid$region <- factor(grid$region, levels = c("Heart", "Shadow", "Chase", "Waste"))
  
  return(grid)
}

statcast_grid <- build_statcast_grid()

# Lookups
avg_woba_lookup <- df %>%
  group_by(balls,strikes,stand,p_throws) %>%
  summarize(avg_woba = mean(woba_value, na.rm=TRUE), .groups="drop")

pitch_odds <- df %>%
  group_by(balls,strikes,stand,p_throws,pitch_type) %>%
  summarize(n=n(), .groups="drop_last") %>%
  mutate(prob = n/sum(n)) %>%
  ungroup()

loc_odds <- df %>%
  group_by(balls,strikes,stand,p_throws,pitch_type,zone) %>%
  summarize(n=n(), .groups="drop_last") %>%
  mutate(prob = n/sum(n)) %>%
  ungroup()

woba_by_pitch <- df %>%
  filter(description %in% c("hit_into_play", "foul", "swinging_strike", "swinging_strike_blocked", "foul_tip")) %>%
  group_by(balls,strikes,stand,p_throws,pitch_type,zone) %>%
  summarize(woba = mean(woba_value, na.rm=TRUE), .groups="drop") %>%
  mutate(woba = replace_na(woba,0))


### Take probabilities

#if heart->strike, shadow->50/50, chase & waste ->ball
rigid_take_probs <- df %>%
  filter(description %in% c("ball", "called_strike")) %>%
  group_by(zone) %>%
  summarize(
    ball_rate = mean(description == "ball", na.rm=TRUE),
    strike_rate = mean(description == "called_strike", na.rm=TRUE),
    .groups="drop"
  )

#takes into account overall umpire tendencies over the past year.
empirical_take_probs <- df %>%
  filter(description %in% c("ball", "called_strike")) %>%
  group_by(zone, balls, strikes, stand) %>%
  summarize(
    ball_rate = mean(description == "ball", na.rm=TRUE),
    strike_rate = mean(description == "called_strike", na.rm=TRUE),
    .groups="drop"
  )

# USER INTERFACE
ui <- fluidPage(
  
  titlePanel("Swing Decision Simulator"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      h4("At-Bat Context"),
      
      numericInput("balls","Balls",0,0,3),
      numericInput("strikes","Strikes",0,0,2),
      
      radioButtons("hit_hand","Batter Hand",c("R","L")),
      radioButtons("pitch_hand","Pitcher Hand",c("R","L")),
      
      radioButtons("zone_type", "Umpire Zone Type", c("Rigid", "Empirical")),
      
      hr(),
      
      actionButton("gen_pitch","Throw Pitch!",class="btn-primary")
      
    ),
    
    mainPanel(
      
      h4("Incoming Pitch"),
      
      verbatimTextOutput("pitch_display"),
      
      plotOutput("zone_plot",height="350px"),
      
      conditionalPanel(
        
        condition="input.gen_pitch > 0",
        
        hr(),
        
        radioButtons("decision","Do you swing?",c("yes","no")),
        
        actionButton("submit_decision",
                     "Lock in Decision",
                     class="btn-success"),
        
        br(),br(),
        
        verbatimTextOutput("result_display")
        
      ),
      
      h4("Discipline Score"),
      verbatimTextOutput("score_display")
      
    )
  )
)


# SERVER LOGIC
server <- function(input,output,session){
  
  current_pitch <- reactiveVal(NULL)
  
  score <- reactiveVal(0)
  total <- reactiveVal(0)
  
  
  # Pitch gen
  observeEvent(input$gen_pitch,{
    
    updateRadioButtons(session,"decision",selected=character(0))
    
    available_pitches <- pitch_odds %>%
      filter(balls==input$balls,
             strikes==input$strikes,
             stand==input$hit_hand,
             p_throws==input$pitch_hand)
    
    if(nrow(available_pitches)==0){
      current_pitch(NULL)
      return()
    }
    
    selected_pitch <- sample(
      available_pitches$pitch_type,
      size=1,
      prob=available_pitches$prob
    )
    
    available_locs <- loc_odds %>%
      filter(balls==input$balls,
             strikes==input$strikes,
             stand==input$hit_hand,
             p_throws==input$pitch_hand,
             pitch_type==selected_pitch)
    
    selected_zone <- sample(
      available_locs$zone,
      size=1,
      prob=available_locs$prob
    )
    
    area <- if(selected_zone %in% 1:9){
      "Heart"
    } else if(selected_zone %in% 10:19){
      "Shadow"
    } else if(selected_zone %in% 21:29){
      "Chase"
    } else{
      "Waste"
    }
    
    woba_row <- woba_by_pitch %>%
      filter(balls==input$balls,
             strikes==input$strikes,
             stand==input$hit_hand,
             p_throws==input$pitch_hand,
             pitch_type==selected_pitch,
             zone==selected_zone)
    
    woba_val <- if(nrow(woba_row)>0) woba_row$woba[1] else 0
    
    current_pitch(list(
      pitch=selected_pitch,
      zone=selected_zone,
      area=area,
      woba=woba_val,
      balls=input$balls,
      strikes=input$strikes,
      hit_hand=input$hit_hand,
      pitch_hand=input$pitch_hand
    ))
    
  })
  
  
  # Pitch Display
  output$pitch_display <- renderText({
    
    pit <- current_pitch()
    
    if(is.null(pit)) return("Click 'Throw Pitch!' to start.")
    
    paste0(
      "Pitch Type: ",pit$pitch,"\n",
      "Zone: ",pit$zone,"\n",
      "Area: ",pit$area
    )
  })
  
  
  # Strike Zone Plot
  output$zone_plot <- renderPlot({
    
    pit <- current_pitch()
    
    # label dataframe for overlapping numbers
    grid_labels <- statcast_grid %>% 
      dplyr::group_by(zone) %>% 
      dplyr::slice(1) %>% 
      dplyr::ungroup()
    
    p <- ggplot() +
      
      # zones
      geom_polygon(
        data = statcast_grid,
        aes(x = x, y = y, group = zone, fill = region),
        color = "gray80", linewidth = 0.5
      ) +
      
      # numbering
      geom_text(
        data = grid_labels,
        aes(x = x_label, y = y_label, label = zone),
        color = "#404040", size = 5, family = "sans"
      ) +
      
      # coloring
      scale_fill_manual(
        values = c(
          "Heart" = "#d3a5d8",
          "Shadow" = "#e6ccc9",
          "Chase" = "#e9dfa3",
          "Waste" = "#f0f0f0"
        )
      ) +
      
      # home plate
      annotate(
        "polygon",
        x = c(-1.5, -1.5, 0, 1.5, 1.5),
        y = c(-5.0, -5.3, -5.8, -5.3, -5.0),
        fill = "white", color = "gray60", linewidth = 0.5
      ) +
      
      # coord lock for distortion
      coord_fixed(xlim = c(-4.8, 4.8), ylim = c(-6.0, 4.8)) +
      
      # Background and styling
      theme_void() +
      theme(
        plot.background = element_rect(fill = "#e8e0d5", color = NA),
        panel.background = element_rect(fill = "#e8e0d5", color = NA),
        
        plot.margin = margin(10, 10, 10, 10)
      )
    
    # pitch overlay
    if (!is.null(pit)) {
      pitch_point <- grid_labels %>% dplyr::filter(zone == pit$zone)
      
      p <- p + geom_point(
        data = pitch_point,
        aes(x = x_label, y = y_label),
        color = "red", size = 10, shape = 16
      )
    }
    
    return(p)
  })
  
  # check if ball number is allowed number
  observeEvent(input$balls, {
    if (is.na(input$balls)) return() # Ignores if they delete the number to type a new one
    if (input$balls > 3) updateNumericInput(session, "balls", value = 3)
    if (input$balls < 0) updateNumericInput(session, "balls", value = 0)
  })
  
  # check if strike number is allowed number
  observeEvent(input$strikes, {
    if (is.na(input$strikes)) return()
    if (input$strikes > 2) updateNumericInput(session, "strikes", value = 2)
    if (input$strikes < 0) updateNumericInput(session, "strikes", value = 0)
  })
  
  
  # DECISION EVAL
  decision_result <- eventReactive(input$submit_decision,{
    
    pit <- current_pitch()
    
    if(is.null(pit)) return(NULL)
    
    decision <- input$decision
    
    #switch for empirical vs rigid
    if (input$zone_type == "Empirical") {
      zone_probs <- empirical_take_probs %>%
        filter(zone == pit$zone, 
               balls == pit$balls, 
               strikes == pit$strikes, 
               stand == pit$hit_hand)
      
      if (nrow(zone_probs) == 0) {
        zone_probs <- rigid_take_probs %>% filter(zone == pit$zone)
      }
      
    } else {
      zone_probs <- rigid_take_probs %>% filter(zone == pit$zone)
    }
    
    if(nrow(zone_probs)==0){
      if (pit$zone == "heart"){
        ball_rate <- 0
        strike_rate <- 1
      } else if (pit$zone == "shadow"){
        ball_rate <- 0.5
        strike_rate <- 0.5
      } else if (pit$zone == "chase" || pit$zone == "waste"){
        ball_rate <- 1
        strike_rate <- 0
      } 
      
    } else {
      ball_rate <- zone_probs$ball_rate
      strike_rate <- zone_probs$strike_rate
    }
    
    
    ball_count <- pit$balls
    strike_count <- pit$strikes
    
    ball_value <- avg_woba_lookup %>%
      filter(balls==ball_count,
             strikes==pit$strikes,
             stand==pit$hit_hand,
             p_throws==pit$pitch_hand)
    
    strike_value <- avg_woba_lookup %>%
      filter(balls==pit$balls,
             strikes==strike_count,
             stand==pit$hit_hand,
             p_throws==pit$pitch_hand)
    
    ball_val <- if(nrow(ball_value)==0) 0 else ball_value$avg_woba
    strike_val <- if(nrow(strike_value)==0) 0 else strike_value$avg_woba
    
    ev_take <- ball_rate*ball_val + strike_rate*strike_val
    
    ev_swing <- pit$woba
    
    if (strike_count == 2){
      if (strike_rate == 1){
        ev_take <- 0
      }
    }
    
    correct <- ev_swing > ev_take
    
    if((correct && decision=="yes") || (!correct && decision=="no")){
      grade <- "GOOD DECISION"
      score(score()+1)
    } else{
      grade <- "BAD DECISION"
    }
    
    total(total()+1)
    
    if (decision == "yes") {
      # swing assumes hit so reset count
      new_balls <- 0
      new_strikes <- 0
      
    } else {
      if (ball_rate == 0 && strike_rate == 0) {
        simulated_call <- "ball" 
      } else if (grade == "GOOD DECISION"){
        simulated_call <- "ball"
      } else {
        simulated_call <- "strike"
      }
      
      if (simulated_call == "ball") {
        new_balls <- pit$balls + 1
        new_strikes <- pit$strikes
      } else {
        new_balls <- pit$balls
        new_strikes <- pit$strikes + 1
      }
      
      if (new_balls == 4 || new_strikes == 3) {
        new_balls <- 0
        new_strikes <- 0
      }
    }
    
    updateNumericInput(session, "balls", value = new_balls)
    updateNumericInput(session, "strikes", value = new_strikes)
    
    list(
      grade=grade,
      ev_swing=ev_swing,
      ev_take=ev_take,
      ball_count=new_balls,
      strike_count=new_strikes
    )
  })
  
  output$result_display <- renderText({
    
    res <- decision_result()
    
    if(is.null(res)) return("")
    
    paste0(
      "Result: ",res$grade,"\n",
      "EV Swing: ",round(res$ev_swing,3),"\n",
      "EV Take: ",round(res$ev_take,3), "\n",
      "Count: ", paste0(res$ball_count, "-", res$strike_count, " ")
    )
  })
  
  # SCORE DISPLAY
  output$score_display <- renderText({
    
    if(total()==0) return("No decisions yet.")
    
    paste0(
      "Correct Decisions: ",score(),"/",total(),"\n",
      "Success Rate: ",
      round(100*score()/total(),1),"%"
    )
  })
}

shinyApp(ui=ui, server=server)

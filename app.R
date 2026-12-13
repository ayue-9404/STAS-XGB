# =====================================================
# STAS-XGB Online Calculator
# Personal Prediction + SHAP Individual Explanation
# =====================================================


library(shiny)
library(shinythemes)
library(xgboost)
library(shapviz)



# =====================================================
# Load XGBoost model
# =====================================================

model <- readRDS(
  "final_STAS_XGB_model_v3.rds"
)



# =====================================================
# Training scaling parameters
# =====================================================

train_mean <- c(
  
  GDF15 = 1797.4809705,
  CAR = 0.4643658,
  CEA = 62.7490855,
  Cyfra21_1 = 7.0681268,
  Peak1 = 5.0393805,
  Peak3 = 3.7597935,
  Peak9 = 4.3221386
  
)


train_sd <- c(
  
  GDF15 = 1991.2644526,
  CAR = 0.5458887,
  CEA = 346.4704500,
  Cyfra21_1 = 29.3611906,
  Peak1 = 2.3257121,
  Peak3 = 1.1160536,
  Peak9 = 2.5553388
  
)



# =====================================================
# UI
# =====================================================

ui <- fluidPage(
  
  
  theme = shinytheme("flatly"),
  
  
  tags$head(
    
    tags$style(
      
      HTML(
        "
body{
background-color:#f7fbff;
}

h2,h3{
color:#1F4E79;
font-weight:bold;
}


.result-box{

background:white;
padding:20px;
border-radius:10px;
box-shadow:0 2px 8px rgba(0,0,0,0.15);

}


.high-risk{

color:#D62728;
font-size:30px;
font-weight:bold;

}


.low-risk{

color:#2CA02C;
font-size:30px;
font-weight:bold;

}

"
      )
    )
  ),
  
  
  
  titlePanel(
    
    "STAS-XGB Online Calculator"
    
  ),
  
  
  
  navbarPage(
    
    "",
    
    
    tabPanel(
      
      "Personal Prediction",
      
      
      sidebarLayout(
        
        
        sidebarPanel(
          
          h4(
            "Patient information"
          ),
          
          
          numericInput(
            "GDF15",
            "GDF15 (pg/mL)",
            1000
          ),
          
          
          numericInput(
            "CAR",
            "CAR",
            0.20
          ),
          
          
          numericInput(
            "CEA",
            "CEA (ng/mL)",
            5
          ),
          
          
          numericInput(
            "Cyfra21_1",
            "CYFRA21-1",
            5
          ),
          
          
          numericInput(
            "Peak1",
            "Peak1",
            5
          ),
          
          
          numericInput(
            "Peak3",
            "Peak3",
            3
          ),
          
          
          numericInput(
            "Peak9",
            "Peak9",
            5
          ),
          
          
          actionButton(
            "predict",
            "Predict STAS risk",
            class="btn-primary"
          )
          
        ),
        
        
        
        
        mainPanel(
          
          
          div(
            
            class="result-box",
            
            
            h3(
              "Prediction result"
            ),
            
            
            br(),
            
            
            textOutput(
              "probability"
            ),
            
            
            br(),
            
            
            uiOutput(
              "risk"
            ),
            
            
            hr(),
            
            
            h3(
              "Individual Explanation"
            ),
            
            
            plotOutput(
              "shap_waterfall",
              height="600px"
            )
            
            
          )
          
        )
        
        
      )
      
    ),
    
    
    
    
    # =================================================
    # Model Information
    # =================================================
    
    tabPanel(
      
      "Model Information",
      
      
      fluidPage(
        
        
        h2(
          "STAS-XGB Model Overview"
        ),
        
        
        hr(),
        
        
        h3(
          "Algorithm"
        ),
        
        
        p(
          "Extreme Gradient Boosting (XGBoost)"
        ),
        
        
        h3(
          "Predictors"
        ),
        
        
        tags$ul(
          
          tags$li("GDF15"),
          tags$li("CAR"),
          tags$li("CEA"),
          tags$li("CYFRA21-1"),
          tags$li("Peak1"),
          tags$li("Peak3"),
          tags$li("Peak9")
          
        ),
        
        
        h3(
          "Model Performance"
        ),
        
        
        tableOutput(
          "performance"
        ),
        
        
        hr(),
        
        
        p(
          "Predicted probability ≥0.43 was classified as high probability of STAS."
        )
        
        
      )
      
    )
    
    
  )
  
  
)



# =====================================================
# SERVER
# =====================================================

server <- function(input, output){
  
  
  # store SHAP result
  
  shap_patient <- reactiveVal(NULL)
  
  
  
  
  observeEvent(
    
    input$predict,
    
    {
      
      
      # -------------------------------
      # Raw patient data
      # -------------------------------
      
      new_patient <- data.frame(
        
        GDF15=input$GDF15,
        
        CAR=input$CAR,
        
        CEA=input$CEA,
        
        Cyfra21_1=input$Cyfra21_1,
        
        Peak1=input$Peak1,
        
        Peak3=input$Peak3,
        
        Peak9=input$Peak9
        
      )
      
      
      
      # maintain variable order
      
      new_patient <- new_patient[,c(
        
        "GDF15",
        "CAR",
        "CEA",
        "Cyfra21_1",
        "Peak1",
        "Peak3",
        "Peak9"
        
      )]
      
      
      
      # -------------------------------
      # Z-score normalization
      # Same preprocessing as training
      # -------------------------------
      
      new_patient_scaled <- scale(
        
        new_patient,
        
        center = train_mean,
        
        scale = train_sd
        
      )
      
      
      
      # -------------------------------
      # XGBoost prediction
      # -------------------------------
      
      prob <- predict(
        
        model,
        
        xgb.DMatrix(
          
          as.matrix(new_patient_scaled)
          
        )
        
      )
      
      
      
      # -------------------------------
      # SHAP calculation
      # Use scaled data
      # -------------------------------
      
      shap_patient(
        
        shapviz(
          
          model,
          
          X_pred = as.matrix(new_patient_scaled)
          
        )
        
      )
      
      
      
      risk <- ifelse(
        
        prob >= 0.43,
        
        "High risk",
        
        "Low risk"
        
      )
      
      
      
      
      output$probability <- renderText({
        
        
        paste0(
          
          "Predicted probability of STAS: ",
          
          round(prob*100,2),
          
          "%"
          
        )
        
        
      })
      
      
      
      
      output$risk <- renderUI({
        
        
        if(risk=="High risk"){
          
          
          tags$h2(
            
            class="high-risk",
            
            paste(
              "⚠",
              risk
            )
            
          )
          
          
        }else{
          
          
          tags$h2(
            
            class="low-risk",
            
            paste(
              "✓",
              risk
            )
            
          )
          
        }
        
        
      })
      
      
      
    }
    
  )
  
  
  
  
  # -------------------------------
  # SHAP waterfall plot
  # -------------------------------
  
  
  output$shap_waterfall <- renderPlot({
    
    
    req(
      shap_patient()
    )
    
    
    sv_waterfall(
      
      shap_patient()
      
    )
    
    
  })
  
  
  
  
  # -------------------------------
  # AUROC table
  # -------------------------------
  
  
  output$performance <- renderTable({
    
    
    data.frame(
      
      Cohort=c(
        
        "Training cohort",
        "Internal validation cohort"
        
      ),
      
      AUROC=c(
        
        "0.893",
        "0.864"
        
      )
      
    )
    
    
  })
  
  
  
}



# =====================================================
# Run App
# =====================================================


shinyApp(
  
  ui = ui,
  
  server = server
  
)
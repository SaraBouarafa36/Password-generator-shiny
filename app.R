#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
# Charger les packages nécessaires
library(shiny)
library(shinythemes)

# Fonction pour générer un mot de passe
generate_password <- function(length = 12,
                              use_upper = TRUE,
                              use_numbers = TRUE,
                              use_specials = TRUE) {
  # Jeu de caractères
  lower <- letters
  upper <- LETTERS
  numbers <- 0:9
  specials <- c("!", "@", "#", "$", "%", "&", "*", "?","_","-","/")
  
  # Sélectionner les caractères à inclure
  chars <- lower
  if (use_upper) chars <- c(chars, upper)
  if (use_numbers) chars <- c(chars, numbers)
  if (use_specials) chars <- c(chars, specials)
  
  # Générer le mot de passe
  paste0(sample(chars, size = length, replace = TRUE), collapse = "")
}

# Interface utilisateur
ui <- fluidPage(
  theme = shinytheme('superhero'),
  tags$h1("Obtenir des mots de passes sécurisés pour vos comptes!",
          style = "color: skyblue;
          font-family: 'Arial';
          text-align: center;"),
  tags$h2("Générateur de mots de passe sécurisés",
          style = "color: white;
          font-size: 24px;
          font-style: italic;"),
  sidebarLayout(
    sidebarPanel(
      # Sélectionner la longueur du mot de passe
      numericInput("length",
                   "Longueur du mot de passe :",
                   value = 12,
                   min = 6,
                   max = 12),
      #Cases à cocher pour inclure des options (majuscules, chiffres, caractères spéciaux)
      checkboxInput("upper", "Inclure des majuscules", TRUE), 
      checkboxInput("numbers", "Inclure des chiffres", TRUE),
      checkboxInput("specials", "Inclure des caractères spéciaux", TRUE), 
      #Bouton pour générer un mot de passe
      actionButton("generate", "Générer un mot de passe"),
      br(), # créer des sauts de ligne 
      br(),  
      verbatimTextOutput("password") 
    ),
    mainPanel(
      tags$h3("Votre mot de passe généré est :",
              style = "color: gry;
              font-size: 20px ;"),
      verbatimTextOutput("password_display")
    )
  )
)

# Serveur
server <- function(input, output, session) {
  # Créer un mot de passe réactif
  password <- eventReactive(input$generate, {
    generate_password(
      length = input$length,
      use_upper = input$upper,
      use_numbers = input$numbers,
      use_specials = input$specials
    )
  })
  
  # Afficher le mot de passe
  output$password <- renderText({
    password()
  })
  
  output$password_display <- renderText({
    password()
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)

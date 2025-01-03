sidebar_content <- list(
sidebarMenu(
  # Menu Items
  # Background Menu ----
  menuItem(
    icon = icon("circle-info"),
    text = "Background",
    tabName = "background"
  ),

  # Database details menu ----
  menuItem(
    icon = icon("circle-info"),
    text = "Database details",
    tabName = "database_details"
  ),

  # Characteristics Menu: Incidence, Prevalence, Demographics, etc.
  menuItem(
    icon = icon("user"),
    text = "Characteristics",
    tabName = "characteristics",
    menuSubItem(text = "Incidence",
                tabName = "incidence_results")
  )

)
)

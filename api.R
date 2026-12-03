library(plumber)
library(DBI)
library(RMariaDB)

# Ordinary R function for logging
log_msg <- function(msg) {
  message(Sys.time(), " | ", msg)
}

# Ordinary R function for database storage
save_measurement <- function(distance, location=0, measured) {
  
  # Genbruger din eksisterende connect.R på AWS-serveren
  source("/home/ubuntu/AWS_opgave/connect.R", local = TRUE)
  
  on.exit(dbDisconnect(con))
  
  # Skriver direkte ind i den nye database 'iot' og tabellen 'measurements'
  query <- paste0("INSERT INTO iot.measurements (distance_cm, location, measured_at) VALUES (",distance,",",location,",",measured,")")
  log_msg(query)
  dbExecute(con, query)
}

# Function for handling HTTP requests
receive_measurement <- function(sensor_id = NA, distance_cm = NA, measured_at = NA, res, req) {
  
  log_msg("GET request received")
  log_msg("Status ")
  log_msg(res$status)
  log_msg(req$QUERY_STRING)
  
  location <- suppressWarnings(as.numeric(sensor_id))
  log_msg(paste("ID:", location))
  distance <- suppressWarnings(as.numeric(distance_cm))
  log_msg(paste("Distance:", distance))
  measured <- suppressWarnings(as.numeric(measured_at))
  log_msg(paste("measured_at:", measured))
  
  tryCatch({
    
    save_measurement(distance, location, measured)
    log_msg("Measurement saved to MySQL")
    res$status <- 200
    return("OK")
    
  }, error = function(e) {
    
    log_msg(conditionMessage(e))
    
    res$status <- 500
    return("Database error")
  })
}

# Create the API
api <- pr()

# Register the function as an endpoint
api <- pr_get(
  api,
  path = "/measurement",
  handler = receive_measurement,
  serializer = serializer_text()
)

# Start the HTTP server
pr_run(
  api,
  host = "0.0.0.0",
  port = 8001
)
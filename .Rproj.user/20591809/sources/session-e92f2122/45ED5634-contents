# db_auth.R - Updated version
library(RMySQL)
library(bcrypt)

# Database configuration
db_config <- list(
  host = "localhost",
  dbname = "shiny_auth",
  user = "ochwo@localhost", 
  password = "here@mysql"
)

# Function to get database connection
get_db_connection <- function() {
  tryCatch({
    con <- dbConnect(
      MySQL(),
      host = db_config$host,
      dbname = db_config$dbname,
      user = db_config$user,
      password = db_config$password
    )
    return(con)
  }, error = function(e) {
    message("Database connection error: ", e$message)
    return(NULL)
  })
}

# Updated verify_credentials function
verify_credentials <- function(username, password) {
  con <- get_db_connection()
  
  if (is.null(con)) {
    return(FALSE)
  }
  
  on.exit(dbDisconnect(con), add = TRUE)
  
  # Get user record - using paste0 to construct query
  query <- paste0("SELECT password_hash, active FROM users WHERE username = '", username, "'")
  user <- dbGetQuery(con, query)
  
  # Check if user exists and is active
  if (nrow(user) == 0 || !user$active) {
    return(FALSE)
  }
  
  # Verify password
  return(checkpw(password, user$password_hash))
}

# Updated log_login_attempt function
log_login_attempt <- function(username, ip_address, success) {
  con <- get_db_connection()
  
  if (!is.null(con)) {
    # Using paste0 to construct query
    query <- paste0("INSERT INTO login_attempts (username, ip_address, success) VALUES ('", username, "', '", ip_address, "', ", success, ")")
    dbExecute(con, query)
    dbDisconnect(con)
  }
}

# Updated is_account_locked function
is_account_locked <- function(username) {
  con <- get_db_connection()
  
  if (is.null(con)) {
    return(FALSE)
  }
  
  on.exit(dbDisconnect(con), add = TRUE)
  
  # Using paste0 to construct query
  query <- paste0("SELECT COUNT(*) as attempt_count FROM login_attempts WHERE username = '", username, "' AND success = FALSE AND attempt_time > NOW() - INTERVAL 15 MINUTE")
  result <- dbGetQuery(con, query)
  return(result$attempt_count >= 5)
}

# Updated update_last_login function
update_last_login <- function(username) {
  con <- get_db_connection()
  
  if (!is.null(con)) {
    # Using paste0 to construct query
    query <- paste0("UPDATE users SET last_login = NOW() WHERE username = '", username, "'")
    dbExecute(con, query)
    dbDisconnect(con)
  }
}
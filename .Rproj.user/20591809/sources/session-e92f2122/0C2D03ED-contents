library(bcrypt)
admin_hash <- hashpw("admin123")
user1_hash <- hashpw("password1")
user2_hash <- hashpw("password2")

cat("Admin Hash:", admin_hash, "\n")
cat("User1 Hash", user1_hash, "\n")
cat("user2 Hash", user2_hash, "\n")

# Test with your actual hashes (copy from database)
stored_admin_hash <- "$2a$12$z0oqa9u26gArUhU/3Mz0zuEwm3sVuWB3FStiGPE4bm.8RRNOw2Ofq"

# Verify the password
if (checkpw("admin123", stored_admin_hash)) {
  cat("✅ Admin password verification successful!\n")
} else {
  cat("❌ Admin password verification failed!\n")
}


# Adding something more to this 
# check_users.R
library(RMySQL)
library(DBI)

# Database configuration
db_config <- list(
  host = "localhost",
  dbname = "shiny_auth",
  user = "ochwo@localhost", 
  password = "here@mysql"
)

# Connect to database
con <- dbConnect(
  MySQL(),
  host = db_config$host,
  dbname = db_config$dbname,
  user = db_config$user,
  password = db_config$password
)

# Query all users
users_data <- dbGetQuery(con, "SELECT * FROM users")

# Disconnect
dbDisconnect(con)

# Print the data
print(users_data)

# If you want to see the password hash in full (might be truncated in print)
cat("\nPassword hashes:\n")
for (i in 1:nrow(users_data)) {
  cat(users_data$username[i], ": ", users_data$password_hash[i], "\n\n")
}


# test_functions.R
source("db_auth.R")

# Test 1: Database connection
cat("Testing database connection...\n")
con <- get_db_connection()
if (!is.null(con)) {
  cat("✅ Database connection successful!\n")
  dbDisconnect(con)
} else {
  cat("❌ Database connection failed!\n")
}

# Test 2: Verify credentials
cat("\nTesting credential verification...\n")
# Test with correct credentials
if (verify_credentials("admin", "admin123")) {
  cat("✅ Correct credentials verified successfully!\n")
} else {
  cat("❌ Correct credentials verification failed!\n")
}

# Test with incorrect credentials
if (!verify_credentials("admin", "wrongpassword")) {
  cat("✅ Incorrect credentials correctly rejected!\n")
} else {
  cat("❌ Incorrect credentials were accepted (this is bad)!\n")
}

# Test 3: Check account lockout
cat("\nTesting account lockout...\n")
if (!is_account_locked("admin")) {
  cat("✅ Admin account is not locked (as expected)\n")
} else {
  cat("❌ Admin account is locked unexpectedly!\n")
}




























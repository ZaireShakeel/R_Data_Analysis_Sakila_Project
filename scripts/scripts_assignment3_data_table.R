# scripts_assignment3_data_table.R


library(DBI)

if(requireNamespace("RMariaDB", quietly=TRUE)) {
  drv <- RMariaDB::MariaDB()
} else {
  drv <- RMySQL::MySQL()
}

library(data.table)
library(ggplot2)

# ---------- DB connection ----------
db_host <- "127.0.0.1"     
db_port <- 3306
db_user <- "root"       
db_pass <- "787898"       
db_name <- "sakila"
# ------------------------------------------------

con <- dbConnect(drv, dbname=db_name, host=db_host, port=db_port, user=db_user, password=db_pass)
cat("Connected to database:", db_name, "\n")

# Load tables into data.tables
tables <- c("film","language","inventory","rental","customer","store","payment","staff")
dt_list <- lapply(tables, function(t) {
  message("Loading: ", t)
  dt <- as.data.table(dbGetQuery(con, paste0("SELECT * FROM ", t)))
  setnames(dt, tolower(names(dt)))
  return(dt)
})
names(dt_list) <- tables
film     <- dt_list$film
language <- dt_list$language
inventory<- dt_list$inventory
rental   <- dt_list$rental
customer <- dt_list$customer
store    <- dt_list$store
payment  <- dt_list$payment
staff    <- dt_list$staff

# Print counts to console (evidence)
cat("Rows: film=",nrow(film)," language=",nrow(language)," inventory=",nrow(inventory),"\n")

# Q1: films with rating = 'PG' and rental_duration > 5
film[, rental_duration := as.numeric(rental_duration)]
q1 <- film[rating == "PG" & rental_duration > 5, .(film_id, title, rating, rental_duration)]
cat("Q1 results (sample):\n")
print(head(q1, 30))
fwrite(q1, file = "reports/q1_pg_rental_gt5.csv")

# Q2: average rental rate of films grouped by rating
film[, rental_rate := as.numeric(rental_rate)]
q2 <- film[, .(avg_rental_rate = round(mean(rental_rate, na.rm=TRUE), 2)), by = rating][order(-avg_rental_rate)]
cat("Q2 results:\n")
print(q2)
fwrite(q2, file = "reports/q2_avg_rental_by_rating.csv")

# Q3: count total number of films in each language
# join film.language_id -> language.language_id
setnames(language, "language_id", "language_id")
q3 <- film[, .N, by = language_id][language, on = "language_id"][, .(language = name, film_count = N)][order(-film_count)]
cat("Q3 results:\n")
print(q3)
fwrite(q3, file = "reports/q3_films_by_language.csv")

# Q4: list customers' names and store they belong to
customer[, full_name := paste(first_name, last_name)]
q4 <- customer[, .(customer_id, full_name, store_id)][order(store_id, full_name)]
cat("Q4 results (sample):\n")
print(head(q4, 30))
fwrite(q4, file = "reports/q4_customers_by_store.csv")

# Q5: payment amount, payment date, and staff who processed it
staff[, staff_name := paste(first_name, last_name)]
# ensure staff_id present in payment
# if payment column names differ, adjust: payment has staff_id typically
q5 <- payment[staff, on = .(staff_id), nomatch=0][, .(payment_id = payment_id, amount = amount, payment_date = payment_date, staff = staff_name)]
cat("Q5 results (sample):\n")
print(head(q5, 30))
fwrite(q5, file = "reports/q5_payment_staff.csv")

# Q6: films that are not rented
# rental references inventory_id; inventory has film_id
rented_inventory_ids <- unique(rental$inventory_id)
rented_films <- unique(inventory[inventory_id %in% rented_inventory_ids, film_id])
q6 <- film[!film_id %in% rented_films, .(film_id, title)]
cat("Q6 results (sample):\n")
print(head(q6, 50))
fwrite(q6, file = "reports/q6_not_rented_films.csv")

# Q7: plot of your choice — films per rating (bar chart)
q_plot <- film[, .N, by=rating][order(-N)]
if(!dir.exists("plots")) dir.create("plots", recursive=TRUE)
p <- ggplot(q_plot, aes(x = reorder(rating,-N), y = N)) +
  geom_bar(stat="identity") +
  labs(title="Number of Films per Rating", x="Rating", y="Film Count") +
  theme_minimal()
ggsave("plots/films_per_rating.png", p, width=7, height=4)
print("Saved plot to plots/films_per_rating.png")
print(q_plot)

# Disconnect DB
dbDisconnect(con)
cat("Disconnected from DB. Script finished.\n")

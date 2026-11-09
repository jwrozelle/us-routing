set_maindb_conn <- function() {
  require(DBI)
  require(keyring)
  
  DBI::dbConnect(
    RPostgres::Postgres(),
    host = "localhost",
    port = 5433,
    dbname = "pharmacy",
    user = Sys.getenv("POSTGRES_USER"),
    password = Sys.getenv("POSTGRES_PW")
  )

}

set_conn <- function(db_name = "postgres") {
  require(DBI)
  require(RPostgres)
  
  DBI::dbConnect(
    RPostgres::Postgres(),
    host = "localhost",
    port = 5433,
    dbname = db_name,
    user = Sys.getenv("POSTGRES_USER"),
    password = Sys.getenv("POSTGRES_PW")
  )

}


start_ssh_tunnel <- function() {
  ssh_pw <- Sys.getenv("CONTABO_PW")

  if (!nzchar(ssh_pw)) {
    stop("CONTABO_PW is not set in .Renviron.")
  }

  status <- system2(
    "sshpass",
    args = c(
      "-e",
      "ssh",
      "-fN",
      "-L", "5433:127.0.0.1:5432",
      "-o", "ExitOnForwardFailure=yes",
      "jwrozelle@84.247.163.78"
    ),
    env = paste0("SSHPASS=", ssh_pw)
  )

  if (status != 0) {
    stop("SSH tunnel failed to start.")
  }

  tunnel_pid <- as.integer(
    system(
      "lsof -t -iTCP:5433 -sTCP:LISTEN",
      intern = TRUE
    )[1]
  )

  if (is.na(tunnel_pid)) {
    stop("SSH started, but no process is listening on port 5433.")
  }

  message("SSH tunnel started with PID ", tunnel_pid)

  tunnel_pid
}


close_ssh_tunnel <- function(tunnel_pid) {
  system2("kill", as.character(tunnel_pid))
  message("SSH tunnel closed.")
}
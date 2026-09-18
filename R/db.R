#' Configure database settings
#'
#' Set up or modify database configuration settings in a .env file. These settings
#' are used to establish database connections for storing survey responses.
#'
#' @param host Character string. Database host
#' @param dbname Character string. Database name
#' @param port Character string. Database port
#' @param user Character string. Database user
#' @param table Character string. Table name
#' @param password Character string. Database password
#' @param interactive Logical. Whether to use interactive setup. Defaults to TRUE if no parameters provided
#'
#' @return Invisibly returns a list of the current configuration settings
#'
#' @examples
#' if (interactive()) {
#'   # Interactive setup
#'   sd_db_config()
#'
#'   # Update specific settings
#'   sd_db_config(table = "new_table")
#'
#'   # Update multiple settings
#'   sd_db_config(
#'     host = "new_host",
#'     port = "5433",
#'     table = "new_table"
#'   )
#' }
#'
#'
#' @family database functions
#' @seealso
#' * [sd_db_connect()] to connect to the database
#'
#' @export
sd_db_config <- function(
    host = NULL,
    dbname = NULL,
    port = NULL,
    user = NULL,
    table = NULL,
    password = NULL,
    interactive = NULL
) {
    path <- getwd()
    env_file <- file.path(path, ".env")

    # Get current values if file exists
    current <- list(
        host = "localhost",
        port = "6543",
        dbname = "postgres",
        user = "username",
        password = "password",
        table = "responses"
    )

    # If .env exists, read current values
    if (file.exists(env_file)) {
        dotenv::load_dot_env(env_file)
        current$host <- Sys.getenv("SD_HOST", current$host)
        current$port <- Sys.getenv("SD_PORT", current$port)
        current$dbname <- Sys.getenv("SD_DBNAME", current$dbname)
        current$user <- Sys.getenv("SD_USER", current$user)
        current$password <- Sys.getenv("SD_PASSWORD", current$password)
        current$table <- Sys.getenv("SD_TABLE", current$table)
    }

    # If no parameters provided and interactive not set, default to interactive
    if (
        is.null(interactive) &&
            all(sapply(
                list(host, dbname, port, user, table, password),
                is.null
            ))
    ) {
        interactive <- TRUE
    } else if (is.null(interactive)) {
        interactive <- FALSE
    }

    if (interactive) {
        # Interactive setup
        cli::cli_h1("Database Configuration Setup")
        cli::cli_text("Press Enter to keep current value shown in brackets\n")

        # Get host
        input <- readline(sprintf("Host [%s]: ", current$host))
        host <- if (input == "") current$host else input

        # Get port
        input <- readline(sprintf("Port [%s]: ", current$port))
        port <- if (input == "") current$port else input

        # Get dbname
        input <- readline(sprintf("Database name [%s]: ", current$dbname))
        dbname <- if (input == "") current$dbname else input

        # Get user
        input <- readline(sprintf("User [%s]: ", current$user))
        user <- if (input == "") current$user else input

        # Get password
        input <- readline(sprintf(
            "Password [%s]: ",
            if (current$password == "") "" else "****"
        ))
        password <- if (input == "") current$password else input

        # Get table
        input <- readline(sprintf("Table name [%s]: ", current$table))
        table <- if (input == "") current$table else input
    } else {
        # For non-interactive mode, use current values if not provided
        host <- if (!is.null(host)) host else current$host
        port <- if (!is.null(port)) port else current$port
        dbname <- if (!is.null(dbname)) dbname else current$dbname
        user <- if (!is.null(user)) user else current$user
        password <- if (!is.null(password)) password else current$password
        table <- if (!is.null(table)) table else current$table
    }

    # Create template content using direct variables
    template <- paste(
        "# Database connection settings for surveydown",
        sprintf("SD_HOST=%s", host),
        sprintf("SD_PORT=%s", port),
        sprintf("SD_DBNAME=%s", dbname),
        sprintf("SD_USER=%s", user),
        sprintf("SD_TABLE=%s", table),
        sprintf("SD_PASSWORD=%s", password),
        sep = "\n"
    )

    # Write template to file
    writeLines(template, env_file)

    # Add to .gitignore
    gitignore_path <- file.path(path, ".gitignore")
    if (file.exists(gitignore_path)) {
        gitignore_content <- readLines(gitignore_path)
        if (!".env" %in% gitignore_content) {
            write("\n.env", gitignore_path, append = TRUE)
        }
    } else {
        write(".env", gitignore_path)
    }

    cli::cli_alert_success("Database configuration updated")

    # Show current config with the new values
    cli::cli_h2("Current database configuration:")
    cli::cli_text("SD_HOST={host}")
    cli::cli_text("SD_PORT={port}")
    cli::cli_text("SD_DBNAME={dbname}")
    cli::cli_text("SD_USER={user}")
    cli::cli_text("SD_TABLE={table}")
    cli::cli_text("SD_PASSWORD={if(password == '') '' else '****'}")

    # Return new configuration
    current <- list(
        host = host,
        dbname = dbname,
        port = port,
        user = user,
        password = password,
        table = table
    )
    invisible(current)
}

#' Connect to database
#'
#' Establish a connection to the database using settings from .env file. This function
#' creates a connection pool for efficient database access and provides options for
#' local data storage when needed.
#'
#' @param env_file Character string. Path to the env file. Defaults to ".env"
#' @param ignore Logical. If `TRUE`, data will be saved to a local CSV file
#' instead of the database. Defaults to `FALSE`.
#' @param gssencmode Character string. The GSS encryption mode for the database
#'   connection. Defaults to `"auto"`. Options are:
#'   - `"auto"`: Tries `"prefer"` first, then falls back to `"disable"` if GSSAPI negotiation fails
#'   - `"prefer"`: Uses GSSAPI encryption if available, plain connection otherwise
#'   - `"disable"`: Disables GSSAPI encryption entirely
#'   NOTE: If you have verified all connection details are correct but still cannot
#'   access the database, try setting this to `"disable"`.
#' @param max_size Integer. Maximum number of connections the pool may open
#'   (`pool::dbPool(maxSize = )`). Defaults to `5`, which bounds what one app
#'   process can hold against a managed PostgreSQL connection limit; upstream
#'   surveydown leaves this at `Inf`.
#'
#' @return A list containing the database connection pool (`db`) and table name (`table`),
#'   or `NULL` if ignore is `TRUE` or if connection fails
#'
#' @examples
#' if (interactive()) {
#'   # Connect using settings from .env
#'   db <- sd_db_connect()
#'
#'   # Use local storage instead of database
#'   db <- sd_db_connect(ignore = TRUE)
#'
#'   # Close connection when done
#'   if (!is.null(db)) {
#'     pool::poolClose(db$db)
#'   }
#' }
#'
#' @export
sd_db_connect <- function(
    env_file = ".env",
    ignore = FALSE,
    gssencmode = "auto",
    max_size = 5
) {
    if (ignore) {
        cli::cli_alert_info(
            "Database connection ignored. Saving data to local CSV file."
        )
        return(NULL)
    }

    # Load environment variables
    if (file.exists(env_file)) {
        dotenv::load_dot_env(env_file)
    } else {
        cli::cli_alert_info(
            "No .env file found. Will attempt existing environment variables."
        )
    }

    # Try to get all required parameters
    params <- list(
        host = Sys.getenv("SD_HOST"),
        port = Sys.getenv("SD_PORT"),
        dbname = Sys.getenv("SD_DBNAME"),
        user = Sys.getenv("SD_USER"),
        password = Sys.getenv("SD_PASSWORD"),
        table = Sys.getenv("SD_TABLE")
    )

    # Quit if database parameters are unavailable
    if (all(params == "")) {
        cli::cli_alert_warning(
            "No .env file found and no environment variables set."
        )
        cli::cli_alert_info("Run the following to configure your database:")
        cli::cli_code("surveydown::sd_db_config()")
        return(NULL)
    }

    # Check for missing required parameters
    missing <- names(params)[!nchar(unlist(params))]
    if (length(missing) > 0) {
        cli::cli_alert_warning("Missing required database configuration:")
        cli::cli_bullets(paste0("* ", missing))
        return(NULL)
    }

    # First attempt with the specified gssencmode
    tryCatch(
        {
            pool <- try_db_connection(params, gssencmode, max_size)
            cli::cli_alert_success("Successfully connected to the database.")
            return(list(db = pool, table = params$table))
        },
        error = function(e) {
            # Try fallback if we're in "auto" mode
            if (gssencmode == "auto") {
                message(
                    "Initial connection failed, retrying with gssencmode='disable'..."
                )

                tryCatch(
                    {
                        pool <- try_db_connection(params, "disable", max_size)
                        cli::cli_alert_success(
                            "Successfully connected to the database with gssencmode='disable'."
                        )
                        return(list(db = pool, table = params$table))
                    },
                    error = function(e2) {
                        # Both attempts failed
                        cli::cli_alert_warning(
                            "Failed to connect to the database with both gssencmode='prefer' and 'disable':"
                        )
                        cli::cli_text(conditionMessage(e2))
                        cli::cli_text("")
                        return(NULL)
                    }
                )
            } else {
                # Not a GSSAPI error or not in auto mode, just fail normally
                cli::cli_alert_warning("Failed to connect to the database:")
                cli::cli_text(conditionMessage(e))
                cli::cli_text("")
                return(NULL)
            }
        }
    )
}

#' Fetch data from a database table with automatic reactivity detection
#'
#' This function retrieves all data from a specified table in a database.
#' It automatically detects whether it's being used in a reactive context
#' (e.g., within a 'shiny' application) and behaves accordingly. In a reactive
#' context, it returns a reactive expression that automatically refreshes
#' the data at specified intervals.
#'
#' @param db A list containing database connection details created using
#'  `sd_db_config()`. Must have elements:
#'   \itemize{
#'     \item `db`: A `DBI` database connection object
#'     \item `table`: A string specifying the name of the table to query
#'   }
#' @param table Character string. Database table name to obtain data from,
#' overrides the table provided in the `db` argument. Defaults to `NULL`.
#' @param refresh_interval Numeric. The time interval (in seconds) between data
#'  refreshes when in a reactive context. Default is `NULL`, meaning the data
#'  will not refresh.
#'
#' @return In a non-reactive context, returns a data frame containing all rows
#' and columns from the specified table. In a reactive context, returns a
#' reactive expression that, when called, returns the most recent data from
#' the specified database table.
#'
#' @examples
#' # Non-reactive context example
#' \dontrun{
#'   library(surveydown)
#'
#'   # Assuming you have a database connection called db created using
#'   # sd_database(), you can fetch data with:
#'
#'   data <- sd_get_data(db)
#'   head(data)
#'
#'   # Reactive context example (inside a surveydown app)
#'
#'   server <- function(input, output, session) {
#'     data <- sd_get_data(db, refresh_interval = 10)
#'
#'     output$data_table <- renderTable({
#'       data()  # Note the parentheses to retrieve the reactive value
#'     })
#'   }
#' }
#' @export
sd_get_data <- function(db, table = NULL, refresh_interval = NULL) {
    if (is.null(db)) {
        warning("Database is not connected, db is NULL")
        return(NULL)
    }

    if (is.null(table)) {
        table <- db$table
    }

    fetch_data <- function() {
        # Check if table exists first
        table_exists <- pool::poolWithTransaction(db$db, function(conn) {
            DBI::dbExistsTable(conn, table)
        })

        if (!table_exists) {
            return(NULL)
        }

        # Only try to read if table exists
        pool::poolWithTransaction(db$db, function(conn) {
            DBI::dbReadTable(conn, table)
        })
    }

    if (!is.null(refresh_interval)) {
        if (is.null(shiny::getDefaultReactiveDomain())) {
            stop(
                'If refresh_interval is set to a positive number, sd_get_data() must be called within a reactive context for the data to continously update in the server.'
            )
        }
        if (!is.numeric(refresh_interval)) {
            stop('refresh_interval must be a positive number')
        }
        if (refresh_interval < 0) {
            stop('refresh_interval must be a positive number')
        }
        return(shiny::reactive({
            shiny::invalidateLater(refresh_interval * 1000)
            fetch_data()
        }))
    } else {
        # If not in a reactive context, just return the data once
        return(fetch_data())
    }
}

# Helper function to convert value to numeric if it looks like a number
# Handles both single values and vectors
try_numeric <- function(x) {
    if (is.null(x) || length(x) == 0) {
        return(x)
    }
    # Handle vectors element-wise
    result <- sapply(
        x,
        function(val) {
            if (is.na(val) || identical(val, "")) {
                return(val)
            }
            # Try to convert to numeric
            numeric_val <- suppressWarnings(as.numeric(val))
            if (!is.na(numeric_val)) {
                return(numeric_val)
            }
            return(val)
        },
        USE.NAMES = FALSE
    )
    return(result)
}

# Helper function to split pipe-separated string into vector
# Used for mc_multiple and mc_multiple_buttons question types
split_multi <- function(x) {
    if (is.null(x) || length(x) == 0) {
        return(x)
    }
    # Only split if it's a single string containing "|"
    if (length(x) == 1 && is.character(x) && grepl("|", x, fixed = TRUE)) {
        return(strsplit(x, "|", fixed = TRUE)[[1]])
    }
    return(x)
}

#' Access question values from survey responses
#'
#' This function provides a functional interface to access question values from
#' the `all_data` reactive values list. It is equivalent to using `all_data$question_id`
#' but allows programmatic access using a string variable or unquoted name.
#' Multiple question IDs can be provided to retrieve multiple values at once.
#'
#' @param ... One or more question IDs to retrieve. Each can be provided as an
#'   unquoted name (e.g., `age`) or a quoted string (e.g., `"age"`).
#' @param as_numeric Logical or NULL. Controls numeric type conversion:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if value looks numeric, converts if so. Non-numeric values stay as character. |
#' | `TRUE` | Force convert: always calls `as.numeric()`. Non-convertible values become `NA`. |
#' | `FALSE` | Never convert: returns value as-is, no detection. |
#'
#' @param as_vector Logical or NULL. Controls splitting of pipe-separated values:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if pipe symbol exists, splits if found. |
#' | `TRUE` | Force split: always splits on pipe. |
#' | `FALSE` | Never split: returns value as-is, no detection. |
#'
#' @return If a single question ID is provided, returns the value of that question.
#'   If multiple question IDs are provided, returns an unnamed vector of values.
#'   Returns `NULL` for any question ID that doesn't exist.
#'
#' @examples
#' \dontrun{
#'   library(surveydown)
#'
#'   server <- function(input, output, session) {
#'     # Single value access - all equivalent:
#'     age1 <- all_data$age
#'     age2 <- sd_values(age)        # Unquoted (recommended)
#'     age3 <- sd_values("age")      # Quoted (also works)
#'
#'     # Multiple values at once:
#'     values <- sd_values(age, name, country)
#'     # Returns values with auto-detection (numeric converted, pipes split)
#'
#'     # Default behavior (NULL) auto-detects and converts numeric values:
#'     age <- sd_values(age)
#'     # If age is "25", returns 25 (numeric)
#'     # If age is "hello", returns "hello" (character, not convertible)
#'
#'     # Force numeric conversion (may produce NA):
#'     val <- sd_values(some_field, as_numeric = TRUE)
#'     # "123" becomes 123, "hello" becomes NA
#'
#'     # Never convert to numeric (e.g., ZIP codes with leading zeros):
#'     zip <- sd_values(zip_code, as_numeric = FALSE)
#'     # "01234" stays as "01234", not converted to 1234
#'
#'     # Default behavior (NULL) auto-detects pipe and splits:
#'     fruits <- sd_values(fav_fruits)
#'     # If value is "apple|banana|orange", returns c("apple", "banana", "orange")
#'     # If value is "apple", returns "apple" (no pipe, no split)
#'
#'     # Force split (even if no pipe present):
#'     vals <- sd_values(some_field, as_vector = TRUE)
#'
#'     # Never split (keep as single string):
#'     raw <- sd_values(fav_fruits, as_vector = FALSE)
#'     # "apple|banana|orange" stays as "apple|banana|orange"
#'
#'     # Check number of selections:
#'     if (length(sd_values(fav_fruits)) > 3) {
#'       # User selected more than 3 fruits
#'     }
#'
#'     # Check if specific option was selected:
#'     if ("apple" %in% sd_values(fav_fruits)) {
#'       # User selected apple
#'     }
#'
#'     sd_server(db = db)
#'   }
#' }
#'
#' @export
sd_values <- function(..., as_numeric = NULL, as_vector = NULL) {
    # Capture all arguments (excluding named params)
    args <- substitute(list(...))[-1] # Remove 'list' from the beginning

    # If no arguments, stop
    if (length(args) == 0) {
        stop("At least one question ID must be provided")
    }

    # Validate as_numeric parameter
    if (!is.null(as_numeric) && !is.logical(as_numeric)) {
        stop("as_numeric must be NULL, TRUE, or FALSE")
    }

    # Validate as_vector parameter
    if (!is.null(as_vector) && !is.logical(as_vector)) {
        stop("as_vector must be NULL, TRUE, or FALSE")
    }

    calling_env <- parent.frame()

    # Check if all_data exists in the calling environment or parent environments
    if (!exists("all_data", envir = calling_env, inherits = TRUE)) {
        stop("all_data not found. Make sure sd_server() has been called.")
    }

    all_data <- get("all_data", envir = calling_env, inherits = TRUE)

    # Convert each argument to a string
    question_id_strs <- sapply(args, function(arg) {
        if (is.character(arg)) {
            # Already a string
            arg
        } else {
            # Convert symbol to string
            deparse(arg)
        }
    })

    # Get all values and apply transformations
    values <- lapply(question_id_strs, function(id) {
        val <- all_data[[id]]

        # Handle as_vector: splitting pipe-separated values
        if (isTRUE(as_vector)) {
            # Force split on pipe (no detection)
            if (!is.null(val) && length(val) == 1 && is.character(val)) {
                val <- strsplit(val, "|", fixed = TRUE)[[1]]
            }
        } else if (isFALSE(as_vector)) {
            # Never split, return as-is (no detection)
            # Do nothing, val stays as-is
        } else {
            # as_vector is NULL: auto-detect, split if pipe found
            val <- split_multi(val)
        }

        # Handle as_numeric: type conversion
        if (isTRUE(as_numeric)) {
            # Force convert to numeric (no detection, may produce NA)
            if (is.null(val)) val else as.numeric(val)
        } else if (isFALSE(as_numeric)) {
            # Never convert, return as-is (no detection)
            val
        } else {
            # as_numeric is NULL: auto-detect, convert if looks numeric
            try_numeric(val)
        }
    })

    # If only one question ID was provided
    if (length(question_id_strs) == 1) {
        result <- values[[1]]
        # For single question, return as-is (could be vector if as_vector = TRUE)
        if (length(result) == 1) {
            return(unname(result))
        }
        return(unname(result))
    }

    # For multiple question IDs, flatten to vector
    values <- unlist(values)
    return(unname(values))
}

#' Access question values from survey responses (alias)
#'
#' This is an alias for [sd_values()].
#'
#' This function provides a functional interface to access question values from
#' the `all_data` reactive values list. It is equivalent to using `all_data$question_id`
#' but allows programmatic access using a string variable or unquoted name.
#' Multiple question IDs can be provided to retrieve multiple values at once.
#'
#' @param ... One or more question IDs to retrieve. Each can be provided as an
#'   unquoted name (e.g., `age`) or a quoted string (e.g., `"age"`).
#' @param as_numeric Logical or NULL. Controls numeric type conversion:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if value looks numeric, converts if so. Non-numeric values stay as character. |
#' | `TRUE` | Force convert: always calls `as.numeric()`. Non-convertible values become `NA`. |
#' | `FALSE` | Never convert: returns value as-is, no detection. |
#'
#' @param as_vector Logical or NULL. Controls splitting of pipe-separated values:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if pipe symbol exists, splits if found. |
#' | `TRUE` | Force split: always splits on pipe. |
#' | `FALSE` | Never split: returns value as-is, no detection. |
#'
#' @return If a single question ID is provided, returns the value of that question.
#'   If multiple question IDs are provided, returns an unnamed vector of values.
#'   Returns `NULL` for any question ID that doesn't exist.
#'
#' @examples
#' \dontrun{
#'   library(surveydown)
#'
#'   server <- function(input, output, session) {
#'     # Single value access - all equivalent:
#'     age1 <- all_data$age
#'     age2 <- sd_value(age)        # Unquoted (recommended)
#'     age3 <- sd_value("age")      # Quoted (also works)
#'
#'     # Multiple values at once:
#'     values <- sd_value(age, name, country)
#'     # Returns values with auto-detection (numeric converted, pipes split)
#'
#'     # Default behavior (NULL) auto-detects and converts numeric values:
#'     age <- sd_value(age)
#'     # If age is "25", returns 25 (numeric)
#'     # If age is "hello", returns "hello" (character, not convertible)
#'
#'     # Force numeric conversion (may produce NA):
#'     val <- sd_value(some_field, as_numeric = TRUE)
#'     # "123" becomes 123, "hello" becomes NA
#'
#'     # Never convert to numeric (e.g., ZIP codes with leading zeros):
#'     zip <- sd_value(zip_code, as_numeric = FALSE)
#'     # "01234" stays as "01234", not converted to 1234
#'
#'     # Default behavior (NULL) auto-detects pipe and splits:
#'     fruits <- sd_value(fav_fruits)
#'     # If value is "apple|banana|orange", returns c("apple", "banana", "orange")
#'     # If value is "apple", returns "apple" (no pipe, no split)
#'
#'     # Force split (even if no pipe present):
#'     vals <- sd_value(some_field, as_vector = TRUE)
#'
#'     # Never split (keep as single string):
#'     raw <- sd_value(fav_fruits, as_vector = FALSE)
#'     # "apple|banana|orange" stays as "apple|banana|orange"
#'
#'     # Check number of selections:
#'     if (length(sd_value(fav_fruits)) > 3) {
#'       # User selected more than 3 fruits
#'     }
#'
#'     # Check if specific option was selected:
#'     if ("apple" %in% sd_value(fav_fruits)) {
#'       # User selected apple
#'     }
#'
#'     sd_server(db = db)
#'   }
#' }
#'
#' @seealso [sd_values()]
#' @export
sd_value <- function(..., as_numeric = NULL, as_vector = NULL) {
    # Evaluate sd_values() in the parent environment to avoid extra frame
    eval(
        substitute(sd_values(
            ...,
            as_numeric = as_numeric,
            as_vector = as_vector
        )),
        parent.frame()
    )
}

# Convert to SQL
r_to_sql_type <- function(r_type) {
    switch(
        toupper(r_type),
        CHARACTER = "TEXT",
        INTEGER = "TEXT",
        DOUBLE = "TEXT",
        LOGICAL = "TEXT",
        FACTOR = "TEXT",
        "TEXT"
    )
}

create_table <- function(data_list, db, table) {
    # Create column definitions
    col_def <- sapply(names(data_list), function(col_name) {
        r_type <- typeof(data_list[[col_name]])
        sql_type <- r_to_sql_type(r_type)
        paste0('"', col_name, '" ', sql_type)
    })

    # Ensure session_id is the first column and set as PRIMARY KEY
    col_def <- c(
        '"session_id" TEXT PRIMARY KEY',
        col_def[names(col_def) != "session_id"]
    )

    # Join column definitions
    col_def_str <- paste(col_def, collapse = ", ")

    create_table_query <- paste0(
        'CREATE TABLE IF NOT EXISTS "',
        table,
        '" (',
        col_def_str,
        ")"
    )

    pool::poolWithTransaction(db, function(conn) {
        # Create the table
        DBI::dbExecute(conn, create_table_query)

        # Enable Row Level Security
        DBI::dbExecute(
            conn,
            paste0('ALTER TABLE "', table, '" ENABLE ROW LEVEL SECURITY;')
        )
    })

    message(paste0('Table "', table, '" created in the database.'))
}

# Solution found in this issue:
# https://github.com/r-dbi/DBI/issues/193
sqlInterpolateList <- function(conn, sql, vars = list(), list_vars = list()) {
    if (length(list_vars) > 0) {
        for (name in names(list_vars)) {
            sql <- sub(
                paste0("\\?", name),
                paste(
                    "?",
                    name,
                    "_list_var",
                    1:length(list_vars[[name]]),
                    sep = "",
                    collapse = " , "
                ),
                sql
            )
        }
        list_vars <- lapply(list_vars, function(sublist) {
            names(sublist) <- paste0("list_var", 1:length(sublist))
            sublist
        }) |>
            unlist()
        # unlist gives names as "outer.inner" but DBI doesn't like names with periods
        names(list_vars) <- sub("\\.", "_", names(list_vars))
        vars <- c(vars, list_vars)
    }
    DBI::sqlInterpolate(conn, sql, .dots = vars)
}

# Add the columns in `fields` that `table` does not have yet, as TEXT.
# `IF NOT EXISTS` makes the statement idempotent, so two processes that
# discover the same missing column at the same time do not race each other
# into a duplicate-column error.
add_missing_columns <- function(conn, table, fields) {
    existing_cols <- DBI::dbListFields(conn, table)
    new_fields <- setdiff(fields, existing_cols)
    for (field in new_fields) {
        DBI::dbExecute(
            conn,
            sprintf(
                'ALTER TABLE %s ADD COLUMN IF NOT EXISTS %s TEXT',
                DBI::dbQuoteIdentifier(conn, table),
                DBI::dbQuoteIdentifier(conn, field)
            )
        )
    }
    c(existing_cols, new_fields)
}

# One write of the changed fields, on one connection checked out of the pool.
# Returns TRUE when the row was written and FALSE when there was nothing to
# write; a database error propagates to the caller after the connection has
# been flagged for re-validation (see below).
upload_once <- function(data_list, db, table, changed_fields) {
    conn <- pool::poolCheckout(db)
    on.exit(pool::poolReturn(conn), add = TRUE)
    # The body is a function so that its early return() leaves the body only.
    # As a bare code block it returned from upload_once() itself, past
    # dbWithTransaction()'s commit, and the connection went back to the pool
    # with its transaction open: every later write on it failed with "Nested
    # transactions not supported".
    write_row <- function() {
            existing_cols <- add_missing_columns(conn, table, names(data_list))

            # Filter data_list to only include existing columns and changed fields
            data_list <- data_list[
                names(data_list) %in%
                    c(
                        "session_id",
                        intersect(changed_fields, existing_cols)
                    )
            ]

            # If there's nothing to update (only session_id), return early
            if (length(data_list) <= 1) {
                return(FALSE)
            }

            # Ensure session_id is the first column
            cols <- c("session_id", setdiff(names(data_list), "session_id"))
            data_list <- data_list[cols]

            # Prepare the placeholders
            placeholders <- paste0("?", names(data_list))

            # Prepare the update set
            update_cols <- setdiff(cols, "session_id")
            update_set <- paste(
                sapply(update_cols, function(col) {
                    sprintf('"%s" = EXCLUDED."%s"', col, col)
                }),
                collapse = ", "
            )

            # Prepare the SQL query template
            query_template <- sprintf(
                'INSERT INTO "%s" ("%s") VALUES (%s) ON CONFLICT (session_id) DO UPDATE SET %s',
                table,
                paste(cols, collapse = '", "'),
                paste(placeholders, collapse = ", "),
                update_set
            )

            # Use sqlInterpolateList to safely insert values
            query <- sqlInterpolateList(
                conn,
                query_template,
                list_vars = data_list
            )

            # Execute the query
            DBI::dbExecute(conn, query)
            TRUE
    }
    tryCatch(
        DBI::dbWithTransaction(conn, write_row()),
        error = function(e) {
            # A connection that died under us (the database was restarted)
            # goes back to the pool and is handed out again until its next
            # scheduled validation, up to `validationInterval` seconds later.
            # Clearing the validation stamp makes the next checkout run the
            # validation query first and replace the connection if it fails.
            pool_metadata <- attr(conn, "pool_metadata")
            if (is.environment(pool_metadata)) {
                pool_metadata$lastValidated <- NULL
            }
            stop(e)
        }
    )
}

# Write the changed fields of one session to the database, retrying on error.
#
# Returns TRUE when the write succeeded (or there was nothing to write) and
# FALSE when every attempt failed. The caller keeps the fields for the next
# page turn in that case, so a transient database error delays the write
# instead of losing it. Each failure is logged to stderr with the session id
# so container logs show which session was affected. The sleeps between
# attempts block the R process, so `backoff` is kept short.
database_uploading <- function(
    data_list,
    db,
    table,
    changed_fields,
    attempts = 3,
    backoff = c(0.5, 2)
) {
    if (is.null(db)) {
        warning("Databasing is not in use")
        return(invisible(FALSE))
    }
    session_id <- data_list[["session_id"]]
    if (is.null(session_id)) {
        session_id <- "<unknown>"
    }
    for (attempt in seq_len(attempts)) {
        ok <- tryCatch(
            {
                upload_once(data_list, db, table, changed_fields)
                TRUE
            },
            error = function(e) {
                message(sprintf(
                    "[surveydown %s] database write failed for session %s (attempt %d of %d): %s",
                    format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                    session_id,
                    attempt,
                    attempts,
                    conditionMessage(e)
                ))
                FALSE
            }
        )
        if (ok) {
            return(invisible(TRUE))
        }
        if (attempt < attempts) {
            Sys.sleep(backoff[min(attempt, length(backoff))])
        }
    }
    message(sprintf(
        "[surveydown %s] giving up on session %s after %d attempts; %d field(s) kept for the next page turn",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
        session_id,
        attempts,
        length(setdiff(intersect(changed_fields, names(data_list)), "session_id"))
    ))
    invisible(FALSE)
}

#' Prepare the response table before the survey takes respondents
#'
#' Creates the response table if it does not exist, adds every column the
#' survey will write, and creates the requested indexes, all idempotently.
#' Run it once when the app process starts, before any respondent arrives,
#' so that no `ALTER TABLE` happens under load: without it, surveydown adds
#' each column the first time a session writes it, and column creation takes
#' an exclusive lock on the table.
#'
#' The columns are the ones surveydown writes: its reserved fields
#' (`session_id`, `time_start`, `time_end`, `current_page`,
#' `exit_survey_rating`, `browser`, `ip_address`), every question id in
#' `_survey/questions.yml` with its `time_q_` timestamp, one `time_p_`
#' timestamp per page in `_survey/pages.rds`, and whatever the app stores
#' itself through `sd_store_value()`, `sd_reactive()` or its own writes to
#' `changed_fields` (`extra_columns`). Columns the app writes but does not
#' list here are still added on first use, as before.
#'
#' Several app processes may call this at the same time; a transaction-level
#' advisory lock on the table name serialises them.
#'
#' @param db A list with `db` (a `pool` connection pool) and `table`, as
#'   returned by [sd_db_connect()]. `NULL` (no database) returns invisibly
#'   without doing anything.
#' @param survey_dir Character string. The folder holding `questions.yml` and
#'   `pages.rds`, written when the survey is rendered. Defaults to `"_survey"`.
#' @param extra_columns Character vector. Column names the app writes beyond
#'   the questions and timestamps, for example ids passed to
#'   `sd_store_value()`. Defaults to none.
#' @param index_exprs Character vector. Index expressions, one per index, as
#'   raw SQL, for example `"upper(trim(q_respondent_id))"` or `"q_id"`. Each
#'   becomes `CREATE INDEX IF NOT EXISTS ... ON <table> (<expr>)` with a name
#'   derived from the expression. Defaults to none.
#' @param quiet Logical. `TRUE` suppresses the summary message. Defaults to
#'   `FALSE`.
#'
#' @return Invisibly, a list with `table`, `columns_added` (the column names
#'   this call created) and `indexes` (the index names it ensured).
#'
#' @examples
#' \dontrun{
#' db <- sd_db_connect()
#' sd_db_prepare(
#'   db,
#'   extra_columns = c("rand_val", "allocation_sum"),
#'   index_exprs = "upper(trim(q_respondent_id))"
#' )
#' }
#' @export
sd_db_prepare <- function(
    db,
    survey_dir = "_survey",
    extra_columns = character(0),
    index_exprs = character(0),
    quiet = FALSE
) {
    if (is.null(db)) {
        return(invisible(NULL))
    }
    if (!is.list(db) || is.null(db$db) || is.null(db$table)) {
        stop("`db` must be the list returned by sd_db_connect()")
    }
    table <- db$table

    questions_file <- file.path(survey_dir, "questions.yml")
    pages_file <- file.path(survey_dir, "pages.rds")
    if (!file.exists(questions_file) || !file.exists(pages_file)) {
        stop(
            "Cannot find ", questions_file, " and ", pages_file,
            "; render the survey first."
        )
    }
    question_ids <- names(yaml::read_yaml(questions_file))
    page_ids <- vapply(readRDS(pages_file), function(p) p$id, character(1))

    columns <- unique(c(
        get_reserved_ids(),
        question_ids,
        paste0("time_q_", question_ids),
        paste0("time_p_", page_ids),
        as.character(extra_columns)
    ))
    bad <- columns[!grepl("^[A-Za-z_][A-Za-z0-9_]*$", columns)]
    if (length(bad) > 0) {
        stop(
            "Column names must be plain identifiers: ",
            paste(bad, collapse = ", ")
        )
    }

    index_names <- vapply(
        as.character(index_exprs),
        function(expr) {
            name <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(expr)))
            substr(paste0(table, "_", name, "_idx"), 1, 63)
        },
        character(1),
        USE.NAMES = FALSE
    )

    added <- pool::poolWithTransaction(db$db, function(conn) {
        tbl <- DBI::dbQuoteIdentifier(conn, table)
        # One process at a time per table; the lock is released at commit.
        DBI::dbExecute(
            conn,
            sprintf(
                "SELECT pg_advisory_xact_lock(hashtext(%s))",
                DBI::dbQuoteString(conn, paste0("surveydown:", table))
            )
        )
        if (!DBI::dbExistsTable(conn, table)) {
            DBI::dbExecute(
                conn,
                sprintf(
                    'CREATE TABLE IF NOT EXISTS %s ("session_id" TEXT PRIMARY KEY, "time_start" TEXT, "time_end" TEXT)',
                    tbl
                )
            )
            DBI::dbExecute(
                conn,
                sprintf('ALTER TABLE %s ENABLE ROW LEVEL SECURITY', tbl)
            )
        }
        before <- DBI::dbListFields(conn, table)
        add_missing_columns(conn, table, columns)
        for (i in seq_along(index_exprs)) {
            DBI::dbExecute(
                conn,
                sprintf(
                    "CREATE INDEX IF NOT EXISTS %s ON %s (%s)",
                    DBI::dbQuoteIdentifier(conn, index_names[i]),
                    tbl,
                    index_exprs[i]
                )
            )
        }
        setdiff(columns, before)
    })

    if (!quiet) {
        message(sprintf(
            'Table "%s" prepared: %d column(s) in place, %d added, %d index(es).',
            table,
            length(columns),
            length(added),
            length(index_names)
        ))
    }
    invisible(list(table = table, columns_added = added, indexes = index_names))
}


#' Connect to a 'PostgreSQL' Database with Automatic Cleanup
#'
#' This function establishes a connection pool to a 'PostgreSQL' database
#' (e.g. Supabase) and sets up automatic cleanup when the 'shiny' session ends.
#'
#' @param host Character string. The host address of the PostgreSQL database.
#' @param dbname Character string. The name of the PostgreSQL database.
#' @param port Integer. The port number for the PostgreSQL database connection.
#' @param user Character string. The username for the PostgreSQL database
#'   connection.
#' @param table Character string. The name of the table to interact with in
#'   the Supabase database.
#' @param password Character string. The password for the PostgreSQL database
#'   connection. NOTE: While you can provide a hard-coded password here, we do
#'   NOT recommend doing so for security purposes. Instead, you should establish
#'   a password with `surveydown::sd_set_password()`, which will create a local
#'   `.Renviron` file that stores your password as a `SURVEYDOWN_PASSWORD`
#'    environment
#'   variable. The `password` argument uses this as the default value, so if you
#'   set a password properly with `surveydown::sd_set_password()`, then you can
#'   safely ignore using the `password` argument here.
#' @param gssencmode Character string. The GSS encryption mode for the database
#'   connection. Defaults to `"prefer"`. NOTE: If you have verified all
#'   connection details are correct but still cannot access the database,
#'   consider setting this to `"disable"`. This can be necessary if you're on a
#'   secure connection, such as a VPN.
#' @param ignore Logical. If `TRUE`, data will be saved to a local CSV file
#'  instead of the database. Defaults to `FALSE`.
#' @param min_size Integer. The minimum number of connections in the pool.
#'  Defaults to 1.
#' @param max_size Integer. The maximum number of connections in the pool.
#'  Defaults to `Inf`.
#'
#' @return A list containing the database connection pool (`db`) and the table
#'  name (`table`), or `NULL` if in ignore mode or if there's an error.
#'
#' @examples
#' if (interactive()) {
#'   # Assuming SURVEYDOWN_PASSWORD is set in .Renviron
#'   db <- sd_database(
#'     host   = "aws-0-us-west-1.pooler.supabase.com",
#'     dbname = "postgres",
#'     port   = "6---",
#'     user   = "postgres.k----------i",
#'     table  = "your-table-name",
#'     ignore = FALSE
#'   )
#'
#'   # Print the structure of the connection
#'   str(db)
#'
#'   # Close the connection pool when done
#'   if (!is.null(db)) {
#'     pool::poolClose(db$db)
#'   }
#' }
#' @export
sd_database <- function(
    host = NULL,
    dbname = NULL,
    port = NULL,
    user = NULL,
    table = NULL,
    password = Sys.getenv("SURVEYDOWN_PASSWORD"),
    gssencmode = "prefer",
    ignore = FALSE,
    min_size = 1,
    max_size = Inf
) {
    # v0.8.0
    .Deprecated("sd_db_connect")

    if (ignore) {
        message("Database connection ignored. Saving data to local CSV file.\n")
        return(NULL)
    }

    # Authentication/Checks for NULL Values
    if (
        is.null(host) |
            is.null(dbname) |
            is.null(port) |
            is.null(user) |
            is.null(table)
    ) {
        message(
            "One or more of the required arguments in sd_database() are NULL, so the database is NOT connected; writing responses to local data.csv file *for previewing purposes only*."
        )
        return(NULL)
    }

    if (!nchar(password)) {
        stop(
            "Please define your password using surveydown::sd_set_password().\n If you just did this, RESTART the R session to make sure the password environment variable is loaded."
        )
    }

    tryCatch(
        {
            pool <- pool::dbPool(
                RPostgres::Postgres(),
                host = host,
                dbname = dbname,
                port = port,
                user = user,
                password = password,
                gssencmode = gssencmode,
                minSize = min_size,
                maxSize = max_size
            )

            # Set up automatic cleanup when the Shiny session ends
            shiny::onStop(function() {
                pool::poolClose(pool)
            })

            message("Successfully connected to the database.")
            return(list(db = pool, table = table))
        },
        error = function(e) {
            stop(paste(
                "Error: Failed to connect to the database.",
                "Details:",
                conditionMessage(e),
                "\nPlease check your connection details:",
                "\n- host:    ",
                host,
                "\n- dbname:  ",
                dbname,
                "\n- port:    ",
                port,
                "\n- user:    ",
                user,
                "\nTo update password, please use surveydown::sd_set_password().",
                "\nIf you have verified all connection details are correct but still cannot access the database, consider setting the 'gssencmode' parameter to 'disable' in the sd_database() function."
            ))
        }
    )
}

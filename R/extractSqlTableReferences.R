#' Extract SQL Table References
#'
#' Reads either:
#' \itemize{
#'   \item A text string containing SQL code (\code{sqlScript}),
#'   \item A file path to a single SQL file (\code{sqlFilePath}), or
#'   \item A directory containing multiple SQL files (\code{sqlDirectory})
#' }
#'
#' Then extracts all table references by scanning for relevant SQL keywords
#' (e.g., \code{FROM}, \code{JOIN}, \code{LEFT JOIN}, etc.). It discards CTEs
#' detected via a \code{WITH ... AS (...)} or \code{, ... AS (...)} pattern,
#' replaces parameterized schema definitions with their default values, and
#' removes both block and line comments prior to extraction.
#'
#' If multiple inputs are provided, the following ranking is used:
#' \enumerate{
#'   \item \code{sqlScript} (highest priority),
#'   \item \code{sqlFilePath},
#'   \item \code{sqlDirectory} (lowest priority).
#' }
#'
#' @param sqlScript A character string containing SQL code. If provided, this SQL is processed directly.
#' @param sqlFilePath A character string with the path to a SQL file. If provided, only this file is processed.
#' @param sqlDirectory A character string specifying the path to a directory containing SQL files.
#'   If provided, all \code{.sql} files found in the directory (recursively) will be processed.
#' @param output A character string specifying the output type:
#'   \itemize{
#'     \item \code{"print"}: Prints a nicely formatted summary to the console, returns invisibly.
#'     \item \code{"list"}: Returns a named list, each item containing \code{tables} and \code{table_count}.
#'     \item \code{"table"}: Returns a data.frame with columns \code{file}, \code{tables}, and \code{table_count}.
#'   }
#'
#' @return Depending on the input and the chosen output type:
#'   \itemize{
#'     \item For a single SQL input, a one-element summary (list or data.frame).
#'     \item For a directory, a summary over all found \code{.sql} files (list or data.frame).
#'   }
#'
#' @examples
#' \dontrun{
#'   ## Direct SQL text (highest priority):
#'   sql_string <- "
#'     /* be1_chargen.sql
#'      * PCZ 2017
#'      */
#'     select * from (
#'       select b.chargen_stamm_nr
#'       from sample_dba.be1_charge b
#'       where b.projekt= &device
#'       and b.datum_aus>sysdate- &days
#'       order by b.datum_aus asc
#'     )
#'     where rownum<= &lastLots
#'   "
#'   extractSqlTableReferences(sqlScript = sql_string, output = "print")
#'
#'   ## A single file (if no sqlScript is provided):
#'   extractSqlTableReferences(sqlFilePath = "path/to/query.sql", output = "list")
#'
#'   ## An entire directory (if neither sqlScript nor sqlFilePath are provided):
#'   result_df <- extractSqlTableReferences(sqlDirectory = "path/to/sql_repository", output = "table")
#' }
#' @export
extractSqlTableReferences <- function(sqlScript = NULL,
                                      sqlFilePath = NULL,
                                      sqlDirectory = ".",
                                      output = c("print", "list", "table")) {
  output <- match.arg(output)

  # ..................................................
  # 1) Determine which input to use based on ranking:
  #     Priority: sqlScript > sqlFilePath > sqlDirectory
  # ..................................................
  if (!is.null(sqlScript)) {
    inputType <- "sqlScript"
  } else if (!is.null(sqlFilePath)) {
    inputType <- "sqlFilePath"
  } else if (!is.null(sqlDirectory)) {
    inputType <- "sqlDirectory"
  } else {
    stop("Please provide at least one of sqlScript, sqlFilePath, or sqlDirectory.")
  }

  # ..................................................
  # 2) Core Extraction Function: parseSqlForTables
  # ..................................................
  parseSqlForTables <- function(sqlString = NULL, sqlFile = NULL) {
    # If a file path is provided, read the file
    if (!is.null(sqlFile)) {
      if (file.exists(sqlFile)) {
        sqlString <- paste(readLines(sqlFile, warn = FALSE), collapse = "\n")
      } else {
        stop("File path does not exist: ", sqlFile)
      }
    }

    if (is.null(sqlString)) {
      stop("Please provide either sqlString or sqlFile for parseSqlForTables.")
    }

    # Remove block comments (/* ... */)
    cleanedQuery <- gsub("/\\*.*?\\*/", "", sqlString, perl = TRUE)
    # Remove line comments (-- ... up to line end)
    cleanedQuery <- gsub("--[^\\n]*", "", cleanedQuery, perl = TRUE)
    # Replace newlines with spaces & trim extra whitespace
    cleanedQuery <- gsub("[\n\r]", " ", cleanedQuery)
    cleanedQuery <- gsub("\\s+", " ", cleanedQuery)

    # Replace parameterized schema definitions:
    #   1) &<name=... default=...> => default value
    #   2) &some_schema. => remove &some_schema.
    #   3) &some_parameter => remove &some_parameter
    cleanedQuery <- gsub("&<name=([^>]+) default=([^>]+)>", "\\2", cleanedQuery, perl = TRUE)
    cleanedQuery <- gsub("&([a-zA-Z0-9_]+)\\.", "", cleanedQuery, perl = TRUE)
    cleanedQuery <- gsub("&([a-zA-Z0-9_]+)", "", cleanedQuery, perl = TRUE)

    # Identify CTE names:
    #   "WITH" or "," followed by cteName "AS ("
    cteRegex <- "(?i)(?:\\bWITH\\b|,)\\s*([a-zA-Z0-9_]+)\\s+AS\\s*\\("
    cteMatches <- gregexpr(cteRegex, cleanedQuery, perl = TRUE)
    cteStrings <- regmatches(cleanedQuery, cteMatches)[[1]]
    cteNames <- unique(sapply(cteStrings, function(matchString) {
      captureInfo <- regexec(cteRegex, matchString, perl = TRUE)
      captured    <- regmatches(matchString, captureInfo)[[1]]
      if (length(captured) >= 2) captured[2] else NA
    }))

    # Identify table references:
    #   This regex looks for FROM or JOIN keywords (including optional LEFT/RIGHT/ etc.),
    #   possibly preceded by an opening parenthesis.
    tableRegex <- "(?i)\\b(?:FROM|(?:LEFT|RIGHT|FULL|INNER|OUTER)?\\s*JOIN)\\b\\s+(?:\\(\\s*)?((?:[a-zA-Z0-9_]+\\.)?[a-zA-Z0-9_]+)"
    tableMatches <- gregexpr(tableRegex, cleanedQuery, perl = TRUE)
    rawTableStrings <- regmatches(cleanedQuery, tableMatches)[[1]]

    extractTableName <- function(matchString) {
      tableCap <- regexec(tableRegex, matchString, perl = TRUE)
      captured <- regmatches(matchString, tableCap)[[1]]
      if (length(captured) >= 2) captured[2] else NA
    }
    foundTables <- unique(na.omit(sapply(rawTableStrings, extractTableName)))

    # Filter out spurious reserved words (e.g. "select")
    foundTables <- foundTables[!(tolower(foundTables) %in% c("select"))]

    # Remove any matching cteNames from foundTables
    finalTables <- setdiff(foundTables, cteNames)
    # Remove JSON_TABLE references if present
    finalTables <- finalTables[!grepl("JSON_TABLE", finalTables, ignore.case = TRUE)]

    return(finalTables)
  }

  # ..................................................
  # 3) Collate Results based on the chosen input type
  # ..................................................
  extractionSummary <- list()

  if (inputType == "sqlScript") {
    theseTables <- parseSqlForTables(sqlString = sqlScript)
    extractionSummary[["sql_text_input"]] <- list(
      tables = theseTables,
      table_count = length(theseTables)
    )
  } else if (inputType == "sqlFilePath") {
    theseTables <- parseSqlForTables(sqlFile = sqlFilePath)
    extractionSummary[[sqlFilePath]] <- list(
      tables = theseTables,
      table_count = length(theseTables)
    )
  } else if (inputType == "sqlDirectory") {
    allSqlFiles <- list.files(sqlDirectory, pattern = "\\.sql$", recursive = TRUE, full.names = TRUE)
    if (length(allSqlFiles) == 0) {
      stop("No .sql files found in the specified directory.")
    }
    for (file in allSqlFiles) {
      theseTables <- tryCatch({
        parseSqlForTables(sqlFile = file)
      }, error = function(e) {
        warning(sprintf("Error processing file %s: %s", file, e$message))
        character(0)
      })
      extractionSummary[[file]] <- list(
        tables = theseTables,
        table_count = length(theseTables)
      )
    }
  }

  # ..................................................
  # 4) Return or Print the Result
  # ..................................................
  if (output == "list") {
    return(extractionSummary)
  } else if (output == "table") {
    outDataFrame <- data.frame(file = names(extractionSummary), stringsAsFactors = FALSE)
    outDataFrame$tables <- sapply(extractionSummary, function(x) {
      if (length(x$tables) == 0) "" else paste(x$tables, collapse = ", ")
    })
    outDataFrame$table_count <- sapply(extractionSummary, function(x) x$table_count)
    return(outDataFrame)
  } else {  # output == "print"
    printSqlTableSummary(extractionSummary)
    return(invisible(extractionSummary))
  }
}

# Helper: Print a nicely formatted summary
printSqlTableSummary <- function(extractionSummary) {
  cat("SQL Table Reference Overview:\n")
  cat(strrep("=", 50), "\n")
  for (fileName in names(extractionSummary)) {
    entry <- extractionSummary[[fileName]]
    cat(sprintf("File: %s\n", fileName))
    cat(sprintf("Number of tables: %d\n", entry$table_count))
    if (entry$table_count > 0) {
      cat("Tables:\n")
      for (oneTable in entry$tables) {
        cat(sprintf("  - %s\n", oneTable))
      }
    } else {
      cat("No tables found.\n")
    }
    cat(strrep("-", 50), "\n")
  }
}

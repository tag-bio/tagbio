
#' An S3 class representing a data product (aka "FC") on a tag.bio server
#'
#' The tagFC class allows access to a tag.bio data product as if it were an
#' in-memory object.  An instance of this class may be used to filter items,
#' select attributes and ultimately return a table of data from a tag.bio data
#' product.
#'
#' @section Construction:
#' \code{tagFC} objects are not normally created directly, but are instead created using
#' the \code{tbl} method, much like how a database connection is made through \code{dbplyr}.
#'
#' @section Methods:
#' \code{summary(tc)}: Shows all collections in this data product.  Results are returned in a
#' table with columns...
#'
#' @section Miscellaneous:
#' Data products at tag.bio were historically called "flux capacitors" or "FC"s for short.  The
#' "fc" name lives on in some of the internal classes and methods.

#'
#' @seealso
#' Useful links:
#' \itemize{
#' \item \url{https://backtothefuture.fandom.com/wiki/Flux_capacitor} for the origin of "flux capacitor"
#' }
#'
#'
#' @slot con a tagConnect object
#' @slot fc name of the data product.  When running locally, this should be left empty
#' @slot qdelim delimiter character used to separate collection names and collection values
#' @slot qselect list of attribute selections.  Normally this should be set up using \code{select}
#' methods
#' @slot qfilter list of item filters.  Normally this should be set up using \code{filter} methods
#' @slot collection_defs definitions of available collections for this data product.  Populated when
#' a tabio_fc object is first created.
#' @slot url full URL to this data product
#'
#' @examples
#' # connect to local host, no API key required
#' tag_con <- tagConnect()
#'
#' # access to tagFC object from local instance
#' fc <- tbl(tag_con)
#'
#' @export
tagFC <- function(con, fc = "", qdelim = " = ") {
  fc_obj <- list(con = con,
                 fc = fc,
                 qdelim = qdelim,
                 qselect = list(),
                 qfilter = list(),
                 collection_defs = list(),
                 url = "")

  class(fc_obj) <- "tagFC"

  # set up FC URL
  fc_obj$url <- con$url

  if ((fc != "") & (fc != "fc-local")) {
    # A named FC requires a REMOTE services host. If the connection resolved to localhost/empty (e.g. a
    # plugin auto-test with no signed-in session, so no host_url), a named cross-FC call cannot be routed
    # -- localhost serves a single unnamed FC (bare /q), not /fc-svc/<name>. Error clearly instead of
    # silently dialing the local server (which returns a confusing malformed-request error).
    if (con$url == "" || grepl(LOCALHOST, con$url, ignore.case = TRUE) || grepl(LOCALHOST_IP, con$url)) {
      # an engine test run with no user session reaches the other FC directly, by the route its server gives
      if (Sys.getenv(TAGBIO_PLUGIN_TEST) != "") {
        fc_obj$url <- test_fc_url(fc)
        fc_obj$con$test_groups <- TEST_GROUPS
        message("test run: reaching ", fc, " directly at ", fc_obj$url)
        return(fc_obj)
      }
      # classed so a plugin can tell "remote unreachable" from a bug; still an ordinary error
      stop(structure(class = c("tagbio_remote_unavailable", "error", "condition"), list(
        message = paste0("Cannot reach named FC '", fc, "': no remote host is available (the connection ",
                         "resolved to localhost). A named cross-FC call requires a host_url and a signed-in ",
                         "user session. In a plugin auto-test both are absent -- wrap the call in tryCatch ",
                         "and degrade gracefully, or run where the FC is reachable."),
        call = NULL)))
    }
    fc_obj$url <- paste0(fc_obj$url, "/fc-svc/", fc)
  } else if (Sys.getenv(TAGBIO_PLUGIN_CONTEXT) != "" && Sys.getenv(TAGBIO_PLUGIN_TEST) == "" &&
             !(con$url == "" || grepl(LOCALHOST, con$url, ignore.case = TRUE) || grepl(LOCALHOST_IP, con$url))) {
    # an unnamed connection to a remote host would reach that server directly, skipping kung's check of the user
    stop(paste0("A plugin reaches another FC by name through the user's session, e.g. ",
                "tbl(tagConnect(token = parameters$token, host_url = parameters$host_url), \"fc-name\"), ",
                "not by its own address ('", con$url, "'). A direct FC address is only for server-run tests."),
         call. = FALSE)
  }

  fc_obj
}

# A test run's address for another FC: the engine's test_fc_url ({fc} = the FC's name). Set but empty means the
# server has no route configured; unset means an engine before 2.106.4, which assumed the legacy route.
test_fc_url <- function(fc) {
  route <- Sys.getenv(TAGBIO_PLUGIN_TEST_FC_URL, unset = NA)
  if (is.na(route)) route <- LEGACY_TEST_FC_URL
  if (!nzchar(route)) {
    stop(structure(class = c("tagbio_remote_unavailable", "error", "condition"), list(
      message = paste0("This test run can't reach '", fc, "': the FC server has no test_fc_url. Set it in ",
                       "the server's arguments (e.g. test_fc_url=http://{fc}.<namespace>:8000 in the ",
                       "deployment's fcArgs), or guard the call and degrade gracefully."),
      call = NULL)))
  }
  gsub("{fc}", fc, route, fixed = TRUE)
}


# parse JSON from FC
tag_summary_row <- function(x) {

  res <- switch(x$data_function_type,
                numeric = tibble::tibble(collection = x$collection,
                                         collection_type = x$data_function_type,
                                         collection_size =  x$collection_size,
                                         collection_entity_count = NA),
                categorical = tibble::tibble(collection = x$collection,
                                             collection_type = x$data_function_type,
                                             collection_size =  x$collection_size,
                                             collection_entity_count = x$collection_entity_count),
                `numeric-matrix` = tibble::tibble(collection = x$collection,
                                                  collection_type = x$data_function_type,
                                                  collection_size =  x$collection_size,
                                                  collection_entity_count = x$collection_entity_count),
                `categorical-matrix` = tibble::tibble(collection = x$collection,
                                                      collection_type = x$data_function_type,
                                                      collection_size =  x$collection_size,
                                                      collection_entity_count = x$collection_entity_count),
                `data-frame-numeric` = tibble::tibble(collection = x$collection,
                                                    collection_type = x$data_function_type,
                                                    collection_size =  x$collection_size,
                                                    collection_entity_count = x$collection_entity_count))
  return(res)
}

#' @export
summary.tagFC <- function(object, ...) {
  # return collections as a tibble
  coll_tibs <- lapply(get_collection_defs(object), tag_summary_row)
  return(do.call(rbind, coll_tibs))
}

# colnames method
# - returns back a mix of categorical collections and numeric variables

# base::colnames is NOT an S3 generic, so colnames(fc) never dispatched to the tagFC method
# (it silently returned NULL). Make colnames generic here; the default delegates to base, so
# every existing (non-tagFC) colnames() call behaves exactly as before.
#' @export
colnames <- function(x, ...) UseMethod("colnames")

#' @export
colnames.default <- function(x, ...) base::colnames(x, ...)

#' @export
colnames.tagFC <- function(x, ...) {

  # follow the same logic as select for specifying collection names
  qselect <- rlang::enexprs(...)
  analysis_variables <- tag_select_eval(x, !!!qselect)

  if (length(analysis_variables) == 0) {
    # nothing specified, so we do all collections
    analysis_variables <- get_collection_defs(x)
  }

  # loop through collections list and find any numeric collections
  # that need to be expanded
  num_colls <- list()
  cnt <- 1

  for (av in analysis_variables) {
    if (av$data_function_type == "numeric") {
      if (is.null(av$variable)) {
        # not a variable
        num_colls[[cnt]] <- list("data_function_type" = av$data_function_type, "collection" = av$collection)
        cnt <- cnt + 1
      }
    }
  }

  # - lookup variables for num collections
  var_defs <- list()
  if (length(num_colls) > 0) {
    # use the variables method to pull variable data from FC
    jsonPayload <- list(
      groups = c("developer")
    )

    script <- list(
      method = "variable",
      analysis_variables = num_colls
    )

    jsonPayload[['script']] = script
    jsonPayload[['stringify_names']] = "true"

    variables_json <- api_post(x$con, "q", x$url, "json", jsonPayload)

    for (res in variables_json$results) {
      name <- res$values$collection
      if (is.null(var_defs[[name]])) {
        var_defs[[name]] <- list()
      }
      cnt <- length(var_defs[[name]]) + 1
      var_defs[[name]][[cnt]] <- list("collection" = name,
                                      "variable" = res$values$variable)
    }
  }

  # loop through and create column names
  delim <- x$qdelim
  col_names <- c()

  for (av in analysis_variables) {
    if (av$data_function_type == "numeric") {
      if (is.null(av$variable)) {
      # use the values from query
        if (!is.null(var_defs[[av$collection]])) {
          for (res in var_defs[[av$collection]]) {
            col_names <- c(col_names, paste0(res$collection, delim, res$variable))
          }
        }
      } else {
        # just use the existing numeric variable
        col_names <- c(col_names, paste0(av$collection$collection, delim, av$variable))
      }
    } else {
      col_names <- c(col_names, av$collection)
    }
  }
  # Fail loud instead of silently returning character(0): an empty result here would feed
  # all_of()/select() and quietly build a request for NO columns. Localhost single-FC serves in
  # particular may not enumerate collections -- say so rather than hand back nothing.
  if (length(col_names) == 0) {
    stop("colnames(): no collections resolved for the FC at ", x$url,
         ". If this is a localhost single-FC serve, collection enumeration may be unavailable -- pass ",
         "literal collection names to select() rather than relying on colnames()/all_of(). If this is a ",
         "deployed product, check the host and that it exposes collections.", call. = FALSE)
  }
  return(col_names)
}

# Unsupported dplyr/dbplyr verbs on a tagFC: fail LOUD with guidance instead of dispatching to a
# cryptic "no applicable method" or (worse) silently doing the wrong thing. A tagFC is a thin lazy
# handle over the FC query API -- it supports select() + filter() + collect(), not a full dbplyr
# backend. Do the reshaping on the collected local tibble.
tag_unsupported_verb <- function(verb) {
  force(verb)
  function(.data, ...) {
    stop(verb, "() is not supported on a tag.bio FC handle. Supported verbs are select(), filter() ",
         "and collect(); collect() the columns you need into a local tibble first, then ", verb,
         "() that.", call. = FALSE)
  }
}

#' @export
mutate.tagFC <- tag_unsupported_verb("mutate")
#' @export
arrange.tagFC <- tag_unsupported_verb("arrange")
#' @export
group_by.tagFC <- tag_unsupported_verb("group_by")
#' @export
summarise.tagFC <- tag_unsupported_verb("summarise")
#' @export
summarize.tagFC <- tag_unsupported_verb("summarize")
#' @export
rename.tagFC <- tag_unsupported_verb("rename")
#' @export
distinct.tagFC <- tag_unsupported_verb("distinct")

#' @export
info <- function(.data, ...) {
  UseMethod("info", .data)
}

#' @export
info.tagFC <- function(.data) {
  # returns FC provenance information
  return(get_info(.data$url, .data$con))
}

#' @export
print.tagFC <- function(x) {
  list(x$fc)
}

#' @export
get_collection_defs <- function(.data) {
  UseMethod("get_collection_defs", .data)
}

#' @export
get_collection_defs.tagFC <- function(.data) {

  # lazy loaded attribute
  if (length(.data$collection_defs) == 0) {
    # assume not loaded
    # use the collections method to pull summary data from FC
    jsonPayload <- list(
      groups = c("developer")
    )

    # override the default collection query limit of 50k
    collection_limit <- 1000000000

    script <- list(
      method = "collection",
      limit = collection_limit,
      minify = TRUE
    )

    jsonPayload[['script']] = script
    jsonPayload[['stringify_names']] = "true"
    #collections_json <- fc_post_call("q", .data$url, .data$con$api_key,
    #                                 "json", jsonPayload, token = .data$con$token)
    collections_json <- api_post(.data$con, "q", .data$url, "json", jsonPayload)

    .data$collection_defs <- parse_collection_query(collections_json)

  }
  return(.data$collection_defs)
}

# DEPRECATED...
#' @export
get_variable_defs <- function(.data, ...) {
  UseMethod("get_variable_defs", .data)
}

#' @export
get_variable_defs.tagFC <- function(.data, ...) {

  # user supplied list of collections if they desire just a subset
  collection_list <- as.list(substitute(list(...)))[-1]
  collection_list <- unlist(lapply(collection_list, paste))

  # all collections in FC
  collection_defs <- get_collection_defs(.data)

  if (length(collection_list) == 0) {
    # nothing supplied, so use all collections
    collection_list <- names(collection_defs)
  }

  # use the variables method to pull variable data from FC
  jsonPayload <- list(
    groups = c("developer")
  )

  # format collection list
  anl_vars <- lapply(
    collection_list, function(b) {
      list("data_function_type" = collection_defs[[b]]$data_function_type,
           "collection" = collection_defs[[b]]$collection)})

  script <- list(
    method = "variable",
    analysis_variables = anl_vars
  )

  jsonPayload[['script']] = script
  jsonPayload[['stringify_names']] = "true"

  variables_json <- api_post(.data$con, "q", .data$url, "json", jsonPayload)
  var_defs <- parse_variable_query(variables_json)

  return(var_defs)
}

#' @export
get_analysis_variables <- function(.data) {
  UseMethod("get_analysis_variables", .data)
}

#' @export
get_analysis_variables.tagFC <- function(.data) {

  # build up analysis variables from select
  if (length(.data$qselect) == 0) {
    print("ERROR:  Must perform a select before executing FC query")
    return(NA)
  }

  # loop through selects and add to analysis variables
  analysis_variables <- list()
  cnt <- 1
  for (i in c(1:length(.data$qselect))) {
    # TODO - check that results are allowable types...
    av <- tag_select_eval(.data, !!.data$qselect[[i]])
    #if (is(av, "character")) {
    #  # attempt to convert to tag variables

    #} else {
    analysis_variables[[cnt]] <- av
    cnt <- cnt + 1
    #}
  }

  return(analysis_variables)
}

#' @inheritParams dplyr::select
#' @export
#' @importFrom dplyr select
#' @export
select.tagFC <- function(.data, ...) {
  .data$qselect <- c(.data$qselect, rlang::enexprs(...))
  return(.data)
}

#' @inheritParams dplyr::filter
#' @export
#' @importFrom dplyr filter
#' @export
filter.tagFC <- function(.data, ...) {
  .data$qfilter <- c(.data$qfilter, rlang::exprs(...))
  return(.data)
}

#' @export
get_background <- function(.data) {
  UseMethod("get_background", .data)
}

#' @export
get_background.tagFC <- function(.data) {
  # empty background if no filters have been specified
  if (length(.data$qfilter) == 0) {
    # no background selected
    return(NULL)
  }

  # loop through filters and add to criteria
  criteria_list <- list()
  for (i in c(1:length(.data$qfilter))) {
    # TODO - check that results are allowable types...
    criteria_list[[i]] <- to_tag(.data, !!.data$qfilter[[i]])
  }
  # Guard bare is-null: a numeric `= "NaN"` slice (from `is.na(x)`) HANGS the current engine, so
  # reject it with a clear message instead of shipping a query that never returns. `!is.na(x)`
  # (not-null) is already flipped to `!=` by this point, so only an un-negated is.na trips this.
  for (crit in criteria_list) {
    if (is(crit, "NumericSlice") &&
        identical(crit$operator, "=") && identical(as.character(crit$value), "NaN")) {
      stop("is-null on a numeric column (`is.na(x)`) is not supported by the FC engine yet -- it ",
           "hangs. Use `!is.na(x)` for a not-null filter.", call. = FALSE)
    }
  }
  # AND with an empty filter (e.g. `%in% character(0)`) matches nothing; send only that criterion,
  # because the engine rejects other criteria intersected down to an empty set
  if (any(vapply(criteria_list, function(crit) is(crit, "CategoricalNone"), logical(1)))) {
    criteria_list <- list(CategoricalNone())
  }
  bkg <- CategoricalCompound(criteria = criteria_list, operator = "AND")
  return(bkg)
}

#' @inheritParams dplyr::collect
#' @export
#' @importFrom dplyr collect
#' @export
collect.tagFC <- function(x, output_type = "parquet", factors = FALSE, ...) {

  # output_type: "parquet" (default) = the done-right parquet download; "rows"/"csv" forces the legacy
  # CSV path (deprecated fallback + for testing); NULL = server default. The response is sniffed (PAR1)
  # regardless, so parsing is robust to what the FC actually returns (an old FC returns CSV -> still fine).
  tc <- x$con

  qdelim <- paste0("\\s*", x$qdelim, "\\s*")
  jsonPayload <- list(
    groups = c("developer")
  )

  # select: collection_set(...) entries become collection-set data functions, the rest resolve as usual
  selections <- split_collection_sets(x$qselect)
  analysis_variables <- c(tag_select_eval(x, !!!selections$rest), selections$sets)

  # filter
  background <- get_background(x)

  analysis_variables_json <- lapply(analysis_variables, to_json)
  names(analysis_variables_json) <- NULL

  script <- list(
    method = "download",
    analysis_variables = analysis_variables_json
  )
  # an explicit selection that matches nothing (e.g. a set filtered by data_type) returns nothing, not every collection
  if (length(analysis_variables_json) > 0) {
    script[['analysis_variables_all']] <- FALSE
  }

  if (!is.null(background)) {
    script[['background']] <- to_json(background)
  }

  # head(n): a seeded sample of the filtered entities (or of all entities when unfiltered)
  if (!is.null(x$qlimit)) {
    script[['background']] <- list(
      data_function_type = "sample",
      size = x$qlimit$n,
      seed = x$qlimit$seed,
      criterion = if (!is.null(script[['background']])) script[['background']] else
        list(data_function_type = "categorical-all"))
  }

  if (!is.null(output_type)) {
    # "csv" is a friendly alias for the legacy rows output
    script[['output_type']] <- if (identical(output_type, "csv")) "rows" else output_type
  }

  jsonPayload[['script']] = script
  jsonPayload[['stringify_names']] = "true"

  tag_data_frame <- api_post(tc, "q", x$url, "text", jsonPayload = jsonPayload, factors = factors)

  tibble::tibble(tag_data_frame)
}

#' @export
run_protocol <- function(fc, protocol_instance) {
  UseMethod("run_protocol", fc)
}

#' @export
run_protocol.tagFC <- function(fc, protocol_instance) {

  # use the download method to pull data from FC
  tc <- fc$con

  jsonPayload <- list(
    groups = c("developer"),
    protocol_instance = protocol_instance
  )

  #tag_data_frame <- fc_post_call("q", fc$url, tc$api_key, "text",
  #                               jsonPayload, token=tc$token)
  tag_data_frame <- api_post(tc, "q", fc$url, "text", jsonPayload)

  # set up the tagData instance
  tag_data <- tagData(results = tibble::tibble(tag_data_frame))
  return(tag_data)
}

#' @export
run_script <- function(fc, script) {
  UseMethod("run_script", fc)
}

#' @export
run_script.tagFC <- function(fc, script) {

  # use the download method to pull data from FC
  tc <- fc$con

  jsonPayload <- list(
    groups = c("developer"),
    script = script
  )

  #tag_data_frame <- fc_post_call("q", fc$url, tc$api_key, "text",
  #                               jsonPayload, token=tc$token)
  tag_data_frame <- api_post(tc, "q", fc$url, "text", jsonPayload)

  # set up the tagData instance
  tag_data <- tagData(results = tibble::tibble(tag_data_frame))
  return(tag_data)
}


## GENERAL METHODS

parse_collection_values <- function(res_values) {

  if(!is.null(res_values$drt)) { # the minified case
    res_values$data_reference_type <- res_values$drt
    if (res_values$data_reference_type == 't') res_values$data_reference_type = 'categorical'
    if (res_values$data_reference_type == 'n') res_values$data_reference_type = 'numeric'
    if (res_values$data_reference_type == 'tx') res_values$data_reference_type = 'categorical-matrix'
    if (res_values$data_reference_type == 'nx') res_values$data_reference_type = 'numeric-matrix'
    res_values$collection <- res_values$c
    res_values$`collection-size` <- res_values$cs
    res_values$`collection-entity-count` <- res_values$cec
  }

  # 2.52.4 after use data_reference_type, before uses variable_type
  # data_reference_type (new)

  if (is.null(res_values$data_function_type)) {
    if (is.null(res_values$data_reference_type)) {
      variable_type <- res_values$variable_type
    } else {
      variable_type <- res_values$data_reference_type
    }
  } else {
    variable_type <- res_values$data_function_type
  }

  tag_coll <- switch(variable_type,
                     numeric = NumericCollection(collection = res_values$collection,
                                                 collection_size = res_values$`collection-size`),
                     categorical = CategoricalCollection(collection = res_values$collection,
                                                         collection_size = res_values$`collection-size`,
                                                         collection_entity_count = res_values$`collection-entity-count`),
                     `numeric-matrix` = CategoricalCollection(collection = res_values$collection,
                                                              collection_size = res_values$`collection-size`,
                                                              collection_entity_count = res_values$`collection-entity-count`),
                     `categorical-matrix` = CategoricalCollection(collection = res_values$collection,
                                                                  collection_size = res_values$`collection-size`,
                                                                  collection_entity_count = res_values$`collection-entity-count`),
                     `data-frame-numeric` = CategoricalCollection(collection = res_values$collection,
                                                                collection_size = res_values$`collection-size`,
                                                                collection_entity_count = res_values$`collection-entity-count`))
  # matrices are selected by their own type (the engine rejects them as categorical); data-frame-numeric is the old numeric-matrix name
  if (variable_type %in% c("numeric-matrix", "categorical-matrix", "data-frame-numeric")) {
    tag_coll$data_function_type <- if (variable_type == "data-frame-numeric") "numeric-matrix" else variable_type
  }

  return(tag_coll)
}

parse_collection_query <- function(query_res) {
  # parses collection query results to determine collections
  res <- query_res$results
  collection_defs <- lapply(res, function(x) {
    if (!is.null(x$v)) { parse_collection_values(x$v) } # the minified case
    else { parse_collection_values(x$values) } 
  })
  collection_defs <- purrr::set_names(collection_defs, lapply(collection_defs, function(x) {x$collection}))

  return(collection_defs)
}

# TODO - parse variables

parse_variable_values <- function(res_values) {

  # 2.52.4 after use data_reference_type, before uses variable_type
  # data_reference_type (new)

  if (is.null(res_values$data_function_type)) {
    if (is.null(res_values$data_reference_type)) {
      variable_type <- res_values$variable_type
    } else {
      variable_type <- res_values$data_reference_type
    }
  } else {
    variable_type <- res_values$data_function_type
  }

  # TODO - SUPPORT FOR OTHER DATA TYPES...
  tag_var <- switch(variable_type,
                    numeric = NumericVariable(collection = res_values$collection,
                                              variable = res_values$variable),
                    categorical = CategoricalVariable(collection = res_values$collection,
                                                      variable = res_values$variable)
  )
  return(tag_var)
}

parse_variable_query <- function(query_res) {
  # parses variable query results to determine variables
  res <- query_res$results
  variable_defs <- lapply(res, function(x) {parse_variable_values(x$values)})
  variable_defs <- purrr::set_names(variable_defs, lapply(variable_defs, function(x) {x$variable}))

  return(variable_defs)
}

get_info <- function(url, tc) {

  # use s query to get fc info
  #info_json <- fc_post_call("s", url, api_key, token = token)
  info_json <- api_post(tc, "s", url)

  # drop assets for now
  info_json$asset <- NULL

  # update time stamps
  info_json$start_time <- as.POSIXct(as.numeric(info_json$start_time) / 1000,
                                     origin = "1970-01-01",tz = "GMT")
  info_json$data_timestamp <- as.POSIXct(as.numeric(info_json$data_timestamp) / 1000,
                                         origin = "1970-01-01",tz = "GMT")

  return(info_json)
}





#' Keep a reproducible set of N entities
#'
#' Limits a query to \code{n} entities, drawn as a seeded sample of the entities matching the filters so
#' far (or of all entities). The same \code{n} and \code{seed} return the same entities. Entities have no
#' inherent order, so this is a reproducible subset, not "the first n".
#'
#' @param x a tagFC query
#' @param n number of entities
#' @param seed integer seed; change it for a different subset
#' @param ... unused
#' @export
#' @importFrom utils head
head.tagFC <- function(x, n = 6L, seed = 1L, ...) {
  x$qlimit <- list(n = as.integer(n), seed = as.integer(seed))
  return(x)
}

#' List the collection sets of a data product
#'
#' @param fc a tagFC (from \code{tbl(con)} or \code{tbl(con, "fc-name")})
#' @param pattern optional regular expression (case-insensitive) the set names must match
#' @return character vector of collection set names
#' @export
tagListCollectionSets <- function(fc, pattern = NULL) {
  jsonPayload <- list(groups = c("developer"), script = list(method = "collection-set"))
  res <- tryCatch(api_post(fc$con, "q", fc$url, "json", jsonPayload),
                  error = function(e) stop("Listing collection sets needs an FC engine that supports the ",
                                           "'collection-set' query method: ", conditionMessage(e),
                                           call. = FALSE))
  names <- vapply(res$results, function(r) as.character(r$values[["collection-set-name"]]), character(1))
  if (!is.null(pattern)) {
    names <- names[grepl(pattern, names, ignore.case = TRUE)]
  }
  names
}

#' List the collections in a collection set, without downloading their data
#'
#' @param fc a tagFC (from \code{tbl(con)} or \code{tbl(con, "fc-name")})
#' @param collection_set collection set name
#' @param data_type optional "categorical" or "numeric" to keep only that type
#' @return data.frame with one row per collection: collection, data_type, variables, entities
#' @export
tagListCollectionSetMembers <- function(fc, collection_set, data_type = NULL) {
  script <- list(method = "collection", limit = 1000000000,
                 analysis_variables = list(to_json(collection_set(collection_set))))
  res <- api_post(fc$con, "q", fc$url, "json", list(groups = c("developer"), script = script))
  rows <- lapply(res$results, function(r) {
    v <- r$values
    data.frame(collection = flux_name(if (is.list(v$collection)) v$collection$name else v$collection),
               data_type = if (!is.null(v$data_reference_type)) v$data_reference_type else v$data_function_type,
               variables = if (is.null(v[["collection-size"]])) NA_integer_ else v[["collection-size"]],
               entities = if (is.null(v[["collection-entity-count"]])) NA_integer_ else v[["collection-entity-count"]],
               stringsAsFactors = FALSE)
  })
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(collection = character(), data_type = character(), variables = integer(), entities = integer())
  # filtered here: the engine treats a set filtered down to nothing as "every collection"
  if (!is.null(data_type)) {
    out <- out[out$data_type == data_type, , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}

#' Select every collection in a collection set
#'
#' Use inside \code{select()}: \code{tbl(con) |> select(collection_set("Labs")) |> collect()}.
#'
#' @param name collection set name
#' @param data_type optional "categorical" or "numeric" to keep only that type
#' @export
collection_set <- function(name, data_type = NULL) {
  .Object <- list(data_function_type = "collection-set", collection_set = name, data_type = data_type)
  class(.Object) <- "CollectionSet"
  .Object
}

#' @export
to_json.CollectionSet <- function(.Object) {
  json <- list(data_function_type = .Object$data_function_type, collection_set = .Object$collection_set)
  if (!is.null(.Object$data_type)) {
    json[["data_type"]] <- .Object$data_type
  }
  json
}

# collection_set(...) calls inside select() are evaluated here; every other selection goes to tag_select_eval
split_collection_sets <- function(exprs) {
  is_set <- vapply(exprs, function(e) rlang::is_call(e, "collection_set"), logical(1))
  list(sets = lapply(exprs[is_set], rlang::eval_tidy), rest = exprs[!is_set])
}


#' The Ollama API provider
#'
#' Carries the server and model for `decide()`; other verbs dispatch on it only
#'
#' @noRd
api_ollama <- new_class("Ollama", APIProvider, properties = list(
  server = class_character,
  model = class_character
))


#' Ollama decision request: System One body on the local server, no key
#' @noRd
method(decide_request, api_ollama) <- function(.api, .state, .questions, .dry_run = FALSE) {
  parts <- ollama_state_images(.state)
  httr2::request(paste0(sub("/+$", "", .api@server), "/v1/systemone")) |>
    httr2::req_headers("Content-Type" = "application/json") |>
    httr2::req_body_json(
      system_one_body(parts$state, .questions, .api@model, .extra = list(images = as.list(parts$images))),
      auto_unbox = TRUE
    )
}

#' Ollama decision reply: System One answers keyed by question name
#' @noRd
method(parse_decide_response, api_ollama) <- function(.api, .body, .questions) {
  parse_system_one(.body, .questions)
}

#' Answer yes/no, choice and score questions with a local decision model (Ollama)
#'
#' Provider-level implementation behind `decide(.provider = ollama())`.
#'
#' @param .model Model name; default `"clef-flash"`.
#' @param .ollama_server Base URL of the local Ollama server.
#' @inheritParams run_decide
#' @noRd
ollama_decide <- function(.state, .questions, .model = "clef-flash",
                          .ollama_server = "http://localhost:11434",
                          .dry_run = FALSE, .timeout = 60, .max_tries = 3) {
  api <- api_ollama(
    short_name = "ollama",
    long_name = "Ollama",
    api_key_env_var = "",
    server = .ollama_server,
    model = .model
  )
  run_decide(api, .state, .questions, .dry_run, .timeout, .max_tries)
}

#' Convert LLMMessage to Ollama API-Compatible Format
#'
#' Converts the `message_history` of an `LLMMessage` object into the
#' one needed for the Ollama API.
#'
#' @noRd
method(to_api_format, list(LLMMessage, api_ollama)) <- function(.llm, 
                                                                .api) {
  
  ollama_history <- filter_roles(.llm@message_history, c("user", "assistant"))
  lapply(ollama_history, function(m) {
    formatted_message <- format_message(m)
    if (length(formatted_message$images) > 0) {
      list(
        role = m$role,
        content = formatted_message$content,
        images = lapply(formatted_message$images, function(i) i$data)
      )
    } else {
      list(role = m$role, content = formatted_message$content)
    }
  })
}

#' Format messages for Ollama tool calling API
#'
#' Converts assistant tool_calls messages and tool result messages
#' into the format expected by the Ollama API.
#'
#' @noRd
format_ollama_tool_messages <- function(.assistant_message, .tool_results) {
  assistant_msg <- list(
    role = "assistant",
    content = .assistant_message$content %||% "",
    tool_calls = .assistant_message$tool_calls
  )
  
  tool_msgs <- purrr::map(.tool_results, function(result) {
    list(
      role = "tool",
      content = result$content,
      tool_name = result$tool_name
    )
  })
  
  c(list(assistant_msg), tool_msgs)
}

#' A function to get metadata from Ollama responses
#'
#' @noRd
method(extract_metadata, list(api_ollama,class_list))<- function(.api,.response) {
  list(
    model             = .response$model,
    timestamp         = lubridate::as_datetime(.response$created_at),
    prompt_tokens     = .response$prompt_eval_count,
    completion_tokens = .response$eval_count,
    total_tokens      = .response$prompt_eval_count + .response$eval_count,
    stream            = FALSE,
    specific_metadata = list(
      done_reason     = .response$done_reason,
      total_duration_ns  = .response$total_duration,
      load_duration_ns   = .response$load_duration,
      eval_duration_ns   = .response$eval_duration
    ) 
  )
}  

#' Parse one Ollama stream line
#'
#' Ollama sends newline-delimited JSON rather than SSE; one complete object per
#' line, with `done = TRUE` on the last. Every object is kept, including the
#' terminal one, which is where the token counts live.
#'
#' @noRd
method(parse_stream_event, api_ollama) <- function(.api, .chunk) {
  parsed <- parse_stream_json(.chunk[[1]])
  if (is.null(parsed)) return(stream_event("noop"))

  if (!is.null(parsed$error)) {
    return(stream_event("error", error = parsed$error, keep = TRUE, event = parsed))
  }

  if (isTRUE(parsed$done)) {
    return(stream_event("meta", done = TRUE, keep = TRUE, event = parsed))
  }

  thinking <- parsed$message$thinking
  if (!is.null(thinking) && nzchar(thinking)) {
    return(stream_event("thinking", text = thinking, keep = TRUE, event = parsed))
  }

  stream_event("text", text = parsed$message$content, keep = TRUE, event = parsed)
}



#' Rebuild an Ollama message body from its stream events
#'
#' Ollama streams one JSON object per token and sends tool calls whole, with
#' `arguments` already parsed, so only the text needs joining. Calls are
#' collected in arrival order rather than by `function$index`: the index is
#' present in the recorded stream but is not documented as stable, and arrival
#' order is what the blocking response returns.
#'
#' @noRd
method(assemble_stream_body, list(api_ollama, class_list)) <- function(.api, .events) {
  text     <- character()
  thinking <- character()
  calls    <- list()
  envelope <- list()

  for (event in .events) {
    envelope <- merge_stream_envelope(
      envelope, event,
      c("model", "created_at", "done", "done_reason", "total_duration",
        "load_duration", "prompt_eval_count", "prompt_eval_duration",
        "eval_count", "eval_duration")
    )
    msg      <- event$message %||% list()
    text     <- c(text, msg$content %||% character())
    thinking <- c(thinking, msg$thinking %||% character())
    calls    <- append(calls, msg$tool_calls %||% list())
  }

  assembled <- list(role = "assistant", content = paste0(text, collapse = ""))
  if (length(thinking) > 0) assembled$thinking <- paste0(thinking, collapse = "")
  if (length(calls) > 0)    assembled$tool_calls <- calls

  utils::modifyList(envelope, list(message = assembled))
}

#' A chat parsing method for Ollama to extract the assitant response
#'
#' @noRd
method(parse_chat_response, list(api_ollama,class_list)) <- function(.api,.content) {
  api_label <- .api@long_name 
  if("error" %in% names(.content)){
    sprintf("%s returned an Error:\nMessage: %s",
            api_label,
            .content$error) |>
      stop()
  }
  
  .content$message$content
}



#' A method to run tool calls on Ollama and create the expected response
#'
#' @noRd
method(run_tool_calls, list(api_ollama, class_list, class_list)) <- function(.api, .tool_calls, .tools) {

  tool_results <- purrr::map(.tool_calls, function(tool_call) {
    tool_name <- tool_call$`function`$name
    tool_args <- tool_call$`function`$arguments
    
    if (is.null(tool_args)) {
      tool_args <- list()
    }
    
    matching_tool <- purrr::keep(.tools, ~ .x@name == tool_name)
    
    if (length(matching_tool) == 0) {
      warning(sprintf("No matching tool found for: %s", tool_name))
      return(NULL)
    }
    
    tool_function <- matching_tool[[1]]@func
    
    tool_result <- tryCatch({
      tool_result_text(tool_function, as.list(tool_args))
    }, error = function(e) {
      paste("Error executing tool:", e$message)
    })
    
    list(
      tool_name = tool_name,
      content = as.character(tool_result)
    )
  })
  
  purrr::compact(tool_results)
}

method(has_tool_calls, list(api_ollama, class_any)) <- function(.api, .response) {
  !is.null(.response$raw$content$message$tool_calls) &&
    length(.response$raw$content$message$tool_calls) > 0
}

method(extract_tool_calls, list(api_ollama, class_any)) <- function(.api, .response)
  .response$raw$content$message$tool_calls

method(append_tool_messages, list(api_ollama, class_any, class_any, class_any)) <-
  function(.api, .request_body, .response, .tool_results) {
    assistant_message <- .response$raw$content$message
    tool_messages <- format_ollama_tool_messages(assistant_message, .tool_results)
    .request_body$messages <- .request_body$messages |> append(tool_messages)
    .request_body
  }


#' Interact with local AI models via the Ollama API
#'
#'
#' @param .llm An LLMMessage object containing the conversation history and system prompt.
#' @param .model Character string specifying the Ollama model to use (default: "qwen3-vl")
#' @param .stream Logical; whether to stream the response (default: FALSE)
#' @param .seed Integer; seed for reproducible generation (default: NULL)
#' @param .json_schema A JSON schema object as R list to enforce the output structure (default: NULL)
#' @param .temperature Float between 0-2; controls randomness in responses (default: NULL)
#' @param .num_ctx Integer; sets the context window size (default: 32768)
#' @param .num_predict Integer; maximum number of tokens to predict (default: NULL)
#' @param .top_k Integer; controls diversity by limiting top tokens considered (default: NULL)
#' @param .top_p Float between 0-1; nucleus sampling threshold (default: NULL)
#' @param .min_p Float between 0-1; minimum probability threshold (default: NULL)
#' @param .mirostat Integer (0,1,2); enables Mirostat sampling algorithm (default: NULL)
#' @param .mirostat_eta Float; Mirostat learning rate (default: NULL)
#' @param .mirostat_tau Float; Mirostat target entropy (default: NULL)
#' @param .repeat_last_n Integer; tokens to look back for repetition (default: NULL)
#' @param .repeat_penalty Float; penalty for repeated tokens (default: NULL)
#' @param .tools Either a single TOOL object or a list of TOOL objects representing the available functions for tool calls.
#' @param .max_tool_rounds Integer; maximum number of tool use iterations for multi-turn tool calling (default: 10).
#'   Set to 1 for single-round tool use, or higher for multi-turn agentic loops.
#' @param .tfs_z Float; tail free sampling parameter (default: NULL)
#' @param .stop Character; custom stop sequence(s) (default: NULL)
#' @param .think Logical or character; controls thinking mode for supported models like Qwen3. Use FALSE to disable, TRUE to enable, or "high"/"medium"/"low" to set effort level (default: NULL - model default)
#' @param .keep_alive Character; How long should the ollama model be kept in memory after request (default: NULL - 5 Minutes)
#' @param .ollama_server String; Ollama API endpoint (default: "http://localhost:11434")
#' @param .timeout Integer; API request timeout in seconds (default: 120)
#' @param .max_tries Integer; maximum number of retries for the request (default: 3)
#' @param .dry_run Logical; if TRUE, returns request object without execution (default: FALSE)
#'
#' @return A new LLMMessage object containing the original messages plus the model's response
#'
#' @details
#' The function provides extensive control over the generation process through various parameters:
#' - Temperature (0-2): Higher values increase creativity, lower values make responses more focused
#' - Top-k/Top-p: Control diversity of generated text
#' - Mirostat: Advanced sampling algorithm for maintaining consistent complexity
#' - Repeat penalties: Prevent repetitive text
#' - Context window: Control how much previous conversation is considered
#'
#' @examples
#' \dontrun{
#' llm_message("user", "Hello, how are you?")
#' response <- ollama_chat(llm, .model = "gemma2", .temperature = 0.7)
#' 
#' # With custom parameters
#' response <- ollama_chat(
#'   llm,
#'   .model = "llama2",
#'   .temperature = 0.8,
#'   .top_p = 0.9,
#'   .num_ctx = 4096
#' )
#' }
#'
#' @export
ollama_chat <- function(.llm,
                   .model = "qwen3.5:4b",
                   .stream = FALSE,
                   .seed = NULL,
                   .json_schema = NULL,
                   .temperature = NULL,
                   .num_ctx = 32768,
                   .num_predict = NULL,
                   .top_k = NULL,
                   .top_p = NULL,
                   .min_p = NULL,
                   .mirostat = NULL,
                   .mirostat_eta = NULL,
                   .mirostat_tau = NULL,
                   .repeat_last_n = NULL,
                   .repeat_penalty = NULL,
                   .tools = NULL,
                   .max_tool_rounds = 10,
                   .tfs_z = NULL,
                   .stop = NULL,
                   .think = NULL,
                   .ollama_server = "http://localhost:11434",
                   .timeout = 120,
                   .max_tries = 3,
                   .keep_alive = NULL,
                   .dry_run = FALSE) {
  built <- do.call(ollama_build_chat_request, mget(names(formals())), quote = TRUE)
  run_chat_pipeline(built, .dry_run)
}

#' Build a Ollama chat request without performing it
#'
#' @noRd
ollama_build_chat_request <- function(.llm,
                   .model = "qwen3.5:4b",
                   .stream = FALSE,
                   .seed = NULL,
                   .json_schema = NULL,
                   .temperature = NULL,
                   .num_ctx = 32768,
                   .num_predict = NULL,
                   .top_k = NULL,
                   .top_p = NULL,
                   .min_p = NULL,
                   .mirostat = NULL,
                   .mirostat_eta = NULL,
                   .mirostat_tau = NULL,
                   .repeat_last_n = NULL,
                   .repeat_penalty = NULL,
                   .tools = NULL,
                   .max_tool_rounds = 10,
                   .tfs_z = NULL,
                   .stop = NULL,
                   .think = NULL,
                   .ollama_server = "http://localhost:11434",
                   .timeout = 120,
                   .max_tries = 3,
                   .keep_alive = NULL,
                   .dry_run = FALSE) {

  # Validate the inputs
  c(
    "Input .llm must be an LLMMessage object" = S7_inherits(.llm, LLMMessage),
    "Input .model must be a string" = is.character(.model),
    "Input .stream must be logical if provided" = is.logical(.stream),
    "Input .json_schema must be NULL or a list or an ellmer type object" = is.null(.json_schema) | is.list(.json_schema) | is_ellmer_type(.json_schema),
    "Input .temperature must be numeric between 0 and 2 if provided" = is.null(.temperature) || (is.numeric(.temperature) && .temperature >= 0 && .temperature <= 2),
    "Input .seed must be an integer-valued numeric if provided" = is.null(.seed) || is_integer_valued(.seed),
    "Input .num_ctx must be a positive integer if provided" = is.null(.num_ctx) || (is_integer_valued(.num_ctx) && .num_ctx > 0),
    "Input .num_predict must be an integer if provided" = is.null(.num_predict) || is_integer_valued(.num_predict),
    "Input .top_k must be a positive integer if provided" = is.null(.top_k) || (is_integer_valued(.top_k) && .top_k > 0),
    "Input .top_p must be numeric between 0 and 1 if provided" = is.null(.top_p) || (is.numeric(.top_p) && .top_p >= 0 && .top_p <= 1),
    "Input .min_p must be numeric between 0 and 1 if provided" = is.null(.min_p) || (is.numeric(.min_p) && .min_p >= 0 && .min_p <= 1),
    "Input .mirostat must be 0, 1, or 2 if provided" = is.null(.mirostat) || (.mirostat %in% c(0, 1, 2)),
    "Input .mirostat_eta must be positive numeric if provided" = is.null(.mirostat_eta) || (is.numeric(.mirostat_eta) && .mirostat_eta > 0),
    "Input .mirostat_tau must be positive numeric if provided" = is.null(.mirostat_tau) || (is.numeric(.mirostat_tau) && .mirostat_tau > 0),
    "Input .repeat_last_n must be integer if provided" = is.null(.repeat_last_n) || is_integer_valued(.repeat_last_n),
    "Input .repeat_penalty must be positive numeric if provided" = is.null(.repeat_penalty) || (is.numeric(.repeat_penalty) && .repeat_penalty > 0),
    "Input .tfs_z must be positive numeric if provided" = is.null(.tfs_z) || (is.numeric(.tfs_z) && .tfs_z > 0),
    "Input .stop must be character if provided" = is.null(.stop) || is.character(.stop),
    "Input .timeout must be a positive integer (seconds)" = is_integer_valued(.timeout) && .timeout > 0,
    "Input .keep_alive must be character" =  is.null(.keep_alive) ||  is.character(.keep_alive),
    "Input .tools must be NULL, a TOOL object, or a list of TOOL objects" = is.null(.tools) || S7_inherits(.tools, TOOL) || (is.list(.tools) && all(purrr::map_lgl(.tools, ~ S7_inherits(.x, TOOL)))),
    "Input .think must be logical or one of 'high', 'medium', 'low' if provided" = is.null(.think) || is.logical(.think) || (.think %in% c("high", "medium", "low")),
    "Input .dry_run must be logical" = is.logical(.dry_run),
    ".max_tool_rounds must be a positive integer" = is_integer_valued(.max_tool_rounds) && .max_tool_rounds >= 1
  ) |>
    validate_inputs()

  api_obj <- api_ollama(short_name = "ollama", long_name = "Ollama",
                        stream_transport = "lines")
  # Get formatted message list for ollama models
  ollama_messages <-  to_api_format(.llm,api_obj)
  
  # Handle JSON schema
  json=FALSE
  if (!is.null(.json_schema)) {
    json=TRUE
  } 
  if (requireNamespace("ellmer", quietly = TRUE)) {
    #Handle ellmer json schemata Objects
    if(S7_inherits(.json_schema,ellmer::TypeObject)){
      .json_schema = to_schema(.json_schema)
    } 
  }
  
  #Put a single tool into a list if only one is provided. 
  tools_def <- if (!is.null(.tools)) {
    if (S7_inherits(.tools, TOOL))  list(.tools) else .tools
  } else {
    NULL
  }
  
  ollama_options <- list(
    temperature = .temperature,
    seed = .seed,
    num_ctx = .num_ctx,
    num_predict = .num_predict,
    top_k = .top_k,
    top_p = .top_p,
    min_p = .min_p,
    mirostat = .mirostat,
    mirostat_eta = .mirostat_eta,
    mirostat_tau = .mirostat_tau,
    repeat_last_n = .repeat_last_n,
    repeat_penalty = .repeat_penalty,
    tfs_z = .tfs_z,
    stop = .stop
  ) |> purrr::compact()
  
  ollama_request_body <- list(
    model = .model,
    messages = ollama_messages,
    options = ollama_options,
    stream = .stream,
    think = .think,
    format = .json_schema,
    tools = if(!is.null(tools_def)) tools_to_api(api_obj,tools_def) else NULL
  )  |> purrr::compact()
  
  # Add keep_alive to request body only if it's provided
  if (!is.null(.keep_alive)) {
    ollama_request_body$keep_alive <- .keep_alive
  }

  # Build the request
  request <- httr2::request(.ollama_server) |>
    httr2::req_url_path("/api/chat") |>
    httr2::req_body_json(ollama_request_body)
  
  new_chat_request(
    .request          = request,
    .api              = api_obj,
    .llm              = .llm,
    .body             = ollama_request_body,
    .tools_def        = tools_def,
    .json             = json,
    .mode             = if (isTRUE(.stream)) "stream" else "value",
    .timeout          = .timeout,
    .max_tries        = .max_tries,
    .max_tool_rounds  = .max_tool_rounds
  )
}


#' Generate Embeddings Using Ollama API
#'
#' Images (PNG, JPEG, GIF, WebP) and WAV or OGG audio need a multimodal embedding model such
#' as `"embeddinggemma-2:740m"` and Ollama 0.40.4 or later. Ollama does not embed video or MP3.
#'
#' @param .input A character vector of texts to embed, a list mixing texts with `img()` and
#'   `audio_file()` objects, or an `LLMMessage` object. A nested list is one fused item with
#'   at most one image and one audio file.
#' @param .model The embedding model identifier (default: "all-minilm").
#' @param .truncate Whether to truncate inputs to fit the model's context length (default: TRUE).
#' @param .ollama_server The URL of the Ollama server to be used (default: "http://localhost:11434").
#' @param .timeout Timeout for the API request in seconds (default: 120).
#' @param .dry_run If TRUE, perform a dry run and return the request object.
#' @param .task `NULL` (default), `"query"` or `"document"`. Adds the EmbeddingGemma 2 task
#'   prefix to text; media get none.
#' @param .dimensions Number of dimensions to return, for models that can shorten their
#'   vectors (default: the model's own size).
#' @return A tibble with columns `input` (text, or a label such as `[IMG] cat.jpg`) and
#'   `embeddings` (list of numeric vectors).
#' @export
ollama_embedding <- function(.input,
                             .model = "qwen3-embedding:0.6b",
                             .truncate = TRUE,
                             .ollama_server = "http://localhost:11434",
                             .timeout = 120,
                             .dry_run=FALSE,
                             .task = NULL,
                             .dimensions = NULL) {

  # Validate the inputs
  c(
    "Input .model must be a string" = is.character(.model),
    "Input .truncate must be logical" = is.logical(.truncate),
    "Input .timeout must be an integer-valued numeric (seconds till timeout)" = is.numeric(.timeout) && .timeout > 0,
    ".dry_run must be logical"                   = is.logical(.dry_run)
  ) |> validate_inputs()
  validate_embed_options(.task, .dimensions)
  
  items <- embed_items(.input)
  input_labels <- embed_labels(items)
  prefix <- embed_task_prefix(.task)
  
  request_body <- list(
    model = .model,
    input = ollama_embed_input(items, prefix),
    truncate = .truncate,
    dimensions = .dimensions
  ) |> purrr::compact()
  
  # Build the request
  request <- httr2::request(.ollama_server) |>
    httr2::req_url_path("/api/embed") |>
    httr2::req_body_json(request_body)
  
  # Return only the request object in a dry run.
  if (.dry_run) {
    return(request)  
  }
  
  extract_embeddings_fn <- function(response_content,error,headers){
    if(error){
      paste0("API error response - ", response_content$error) |>
        stop()
    }
    response_content$embeddings |>
      purrr::map(unlist)
  }
  
  # Perform a standard embedding API request
 perform_embedding_request(.request = request,
                           .timeout = .timeout,
                           .max_tries = 3,
                           .input_texts = input_labels, 
                           .fn_extract_embeddings = extract_embeddings_fn)
}

#' The Ollama `input` field: a character vector for text, a list otherwise
#' @param .items Items from `embed_items()`.
#' @param .prefix Task prefix applied to text parts.
#' @return A character vector or a list of strings and named lists.
#' @noRd
ollama_embed_input <- function(.items, .prefix = "") {
  entries <- lapply(.items, ollama_embed_item, .prefix = .prefix)
  if (embed_is_text_only(.items)) unlist(entries) else entries
}

#' One embed item as an Ollama `input` entry
#'
#' A single text part is a plain string. Anything else is an object with `text`,
#' `image` and `audio` keys holding plain base64 for the media.
#'
#' @param .item An item from `embed_items()`.
#' @param .prefix Task prefix applied to text parts.
#' @return A string or a named list.
#' @noRd
ollama_embed_item <- function(.item, .prefix = "") {
  item <- embed_apply_prefix(.item, .prefix)
  types <- vapply(item$parts, embed_part_type, character(1))
  if (identical(types, "text")) return(item$parts[[1]])
  audio_formats <- vapply(item$parts[types == "audio"], embed_audio_format, character(1))
  c("Ollama embeds at most one image and one audio file per fused item" =
      sum(types == "image") <= 1 && sum(types == "audio") <= 1,
    "Ollama embeds WAV or OGG audio only, not MP3 or other formats" =
      all(audio_formats %in% c("wav", "ogg"))) |> validate_inputs()
  texts <- item$parts[types == "text"]
  media <- item$parts[types != "text"]
  out <- if (length(texts) > 0) list(text = paste(unlist(texts), collapse = " ")) else list()
  c(out, stats::setNames(lapply(media, embed_part_base64), types[types != "text"]))
}


#' Show Ollama's own explanation when a request fails
#'
#' httr2 reports only the HTTP status; Ollama puts the reason in the body.
#'
#' @param .request An httr2 request.
#' @return The request with Ollama's message added to its HTTP errors.
#' @noRd
ollama_req_error <- function(.request) {
  httr2::req_error(.request, body = function(resp) {
    tryCatch(body_error_message(httr2::resp_body_json(resp, check_type = FALSE)),
             error = function(e) NULL)
  })
}


#' Send a Batch of Messages to Ollama API
#'
#' This function creates and submits a batch of messages to the Ollama API
#' Contrary to other batch functions, this functions waits for the batch to finish and receives requests.
#' The advantage compared to sending single messages via `chat()` is that Ollama handles large parallel
#' requests quicker than many individual chat requests.
#'
#' @param .llms A list of LLMMessage objects containing conversation histories.
#' @param .model Character string specifying the Ollama model to use (default: "qwen3.5:4b")
#' @param .stream Logical; must be FALSE (the default), because a batch cannot stream its replies
#' @param .seed Integer; seed for reproducible generation (default: NULL)
#' @param .json_schema A JSON schema object as R list to enforce the output structure (default: NULL)
#' @param .temperature Float between 0-2; controls randomness in responses (default: NULL)
#' @param .num_ctx Integer; sets the context window size (default: 32768)
#' @param .num_predict Integer; maximum number of tokens to predict (default: NULL)
#' @param .top_k Integer; controls diversity by limiting top tokens considered (default: NULL)
#' @param .top_p Float between 0-1; nucleus sampling threshold (default: NULL)
#' @param .min_p Float between 0-1; minimum probability threshold (default: NULL)
#' @param .mirostat Integer (0,1,2); enables Mirostat sampling algorithm (default: NULL)
#' @param .mirostat_eta Float; Mirostat learning rate (default: NULL)
#' @param .mirostat_tau Float; Mirostat target entropy (default: NULL)
#' @param .repeat_last_n Integer; tokens to look back for repetition (default: NULL)
#' @param .repeat_penalty Float; penalty for repeated tokens (default: NULL)
#' @param .tfs_z Float; tail free sampling parameter (default: NULL)
#' @param .stop Character; custom stop sequence(s) (default: NULL)
#' @param .keep_alive Character; How long should the ollama model be kept in memory after request (default: NULL - 5 Minutes)
#' @param .ollama_server String; Ollama API endpoint (default: "http://localhost:11434")
#' @param .timeout Integer; timeout for each request in seconds (default: NULL, no limit). Ollama queues
#'   the requests of a batch, and waiting time counts, so allow enough time for the queue.
#' @param .dry_run Logical; if TRUE, returns request object without execution (default: FALSE)
#'
#' @return A list of updated `LLMMessage` objects, each with the assistant's response added if successful.
#'   A request that fails, for example because it timed out, leaves its error in that element's place
#'   and gives a warning; the other replies are kept. If every request fails, the function stops with
#'   the first error.
#'
#' @details
#' The function provides extensive control over the generation process through various parameters:
#' - Temperature (0-2): Higher values increase creativity, lower values make responses more focused
#' - Top-k/Top-p: Control diversity of generated text
#' - Mirostat: Advanced sampling algorithm for maintaining consistent complexity
#' - Repeat penalties: Prevent repetitive text
#' - Context window: Control how much previous conversation is considered
#'
#' @export
send_ollama_batch <- function(.llms,
                        .model = "qwen3.5:4b",
                        .stream = FALSE,
                        .seed = NULL,
                        .json_schema = NULL,
                        .temperature = NULL,
                        .num_ctx = 32768,
                        .num_predict = NULL,
                        .top_k = NULL,
                        .top_p = NULL,
                        .min_p = NULL,
                        .mirostat = NULL,
                        .mirostat_eta = NULL,
                        .mirostat_tau = NULL,
                        .repeat_last_n = NULL,
                        .repeat_penalty = NULL,
                        .tfs_z = NULL,
                        .stop = NULL,
                        .ollama_server = "http://localhost:11434",
                        .timeout = NULL,
                        .keep_alive = NULL,
                        .dry_run = FALSE) {

  # Validate the inputs
  c(
    ".llms must be a list of LLMMessage objects" = is.list(.llms) && all(sapply(.llms, S7_inherits, LLMMessage)),
    "Input .model must be a string" = is.character(.model),
    "send_ollama_batch() cannot stream replies. Leave .stream at FALSE, or use chat() with .stream = TRUE" = isFALSE(.stream),
    "Input .json_schema must be NULL or a list" = is.null(.json_schema) | is.list(.json_schema),
    "Input .temperature must be numeric between 0 and 2 if provided" = is.null(.temperature) || (is.numeric(.temperature) && .temperature >= 0 && .temperature <= 2),
    "Input .seed must be an integer-valued numeric if provided" = is.null(.seed) || is_integer_valued(.seed),
    "Input .num_ctx must be a positive integer if provided" = is.null(.num_ctx) || (is_integer_valued(.num_ctx) && .num_ctx > 0),
    "Input .num_predict must be an integer if provided" = is.null(.num_predict) || is_integer_valued(.num_predict),
    "Input .top_k must be a positive integer if provided" = is.null(.top_k) || (is_integer_valued(.top_k) && .top_k > 0),
    "Input .top_p must be numeric between 0 and 1 if provided" = is.null(.top_p) || (is.numeric(.top_p) && .top_p >= 0 && .top_p <= 1),
    "Input .min_p must be numeric between 0 and 1 if provided" = is.null(.min_p) || (is.numeric(.min_p) && .min_p >= 0 && .min_p <= 1),
    "Input .mirostat must be 0, 1, or 2 if provided" = is.null(.mirostat) || (.mirostat %in% c(0, 1, 2)),
    "Input .mirostat_eta must be positive numeric if provided" = is.null(.mirostat_eta) || (is.numeric(.mirostat_eta) && .mirostat_eta > 0),
    "Input .mirostat_tau must be positive numeric if provided" = is.null(.mirostat_tau) || (is.numeric(.mirostat_tau) && .mirostat_tau > 0),
    "Input .repeat_last_n must be integer if provided" = is.null(.repeat_last_n) || is_integer_valued(.repeat_last_n),
    "Input .repeat_penalty must be positive numeric if provided" = is.null(.repeat_penalty) || (is.numeric(.repeat_penalty) && .repeat_penalty > 0),
    "Input .tfs_z must be positive numeric if provided" = is.null(.tfs_z) || (is.numeric(.tfs_z) && .tfs_z > 0),
    "Input .stop must be character if provided" = is.null(.stop) || is.character(.stop),
    "Input .timeout must be a positive integer (seconds) if provided" = is.null(.timeout) || (is_integer_valued(.timeout) && .timeout > 0),
    "Input .keep_alive must be character" =  is.null(.keep_alive) ||  is.character(.keep_alive),
    "Input .dry_run must be logical" = is.logical(.dry_run)
  ) |>
    validate_inputs()
  
  api_obj <- api_ollama(short_name = "ollama", long_name = "Ollama",
                        stream_transport = "lines")
  
  # Handle JSON schema
  json=FALSE
  if (!is.null(.json_schema)) {
    json=TRUE
  } 
  if (requireNamespace("ellmer", quietly = TRUE)) {
    #Handle ellmer json schemata Objects
    if(S7_inherits(.json_schema,ellmer::TypeObject)){
      .json_schema = to_schema(.json_schema)
    } 
  }
  
  # Prepare the request lines
  ollama_requests <- lapply(seq_along(.llms), function(i) { 

    # Get messages from each LLMMessage object
    ollama_messages <- to_api_format(.llm = .llms[[i]],
                              .api=api_obj)
    

    ollama_options <- list(
      temperature = .temperature,
      seed = .seed,
      num_ctx = .num_ctx,
      num_predict = .num_predict,
      top_k = .top_k,
      top_p = .top_p,
      min_p = .min_p,
      mirostat = .mirostat,
      mirostat_eta = .mirostat_eta,
      mirostat_tau = .mirostat_tau,
      repeat_last_n = .repeat_last_n,
      repeat_penalty = .repeat_penalty,
      tfs_z = .tfs_z,
      stop = .stop
    ) |> purrr::compact()
    
    ollama_request_body <- list(
      model = .model,
      messages = ollama_messages,
      options = ollama_options,
      stream = .stream,
      format = .json_schema
    )  |> purrr::compact()
    
    # Add keep_alive to request body only if it's provided
    if (!is.null(.keep_alive)) {
      ollama_request_body$keep_alive <- .keep_alive
    }
    
    # Build the request
    request <- httr2::request(.ollama_server) |>
      httr2::req_url_path("/api/chat") |>
      httr2::req_body_json(ollama_request_body) |>
      ollama_req_error()

    if (is.null(.timeout)) request else httr2::req_timeout(request, .timeout)
  })
  

  # Return only the request object in a dry run.
  if (.dry_run) {
    return(ollama_requests)  
  }
  
  ollama_responses <- ollama_requests |>
    httr2::req_perform_parallel(on_error = "continue")

  updated_llms <- lapply(seq_along(.llms), function(i) {
    response <- ollama_responses[[i]]
    if (!inherits(response, "httr2_response")) return(response)

    tryCatch({
      response_content <- httr2::resp_body_json(response)
      add_message(.llm     = .llms[[i]],
                  .role    = "assistant",
                  .content = parse_chat_response(api_obj, response_content),
                  .json    = json,
                  .meta    = extract_metadata(api_obj, response_content))
    }, error = function(e) e)
  })
  names(updated_llms) <- names(.llms)

  failed <- !vapply(updated_llms, S7_inherits, logical(1), LLMMessage)
  if (length(failed) > 0 && all(failed)) rlang::cnd_signal(updated_llms[[1]])
  if (any(failed)) {
    warning(sprintf(
      "%d of %d requests failed; those elements hold the condition rather than an LLMMessage.",
      sum(failed), length(failed)
    ), call. = FALSE)
  }

  return(updated_llms)
}


#' Retrieve and return model information from the Ollama API
#' 
#' This function connects to the Ollama API and retrieves information 
#' about available models, returning it as a tibble.
#' @return A tibble containing model information, or NULL if no models are found.
#' @param .ollama_server The URL of the ollama server to be used
#' @export
ollama_list_models <- function(.ollama_server = "http://localhost:11434") {
  
  # Perform the request and save the response
  response <- httr2::request(.ollama_server) |>
    httr2::req_url_path("/api/tags") |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  
  # Check if 'models' key exists in the response
  if (!is.null(response$models)) {
    models <- response$models
    
    # Create a tibble with model information
    model_info <- tibble::tibble(
      name = sapply(models, function(model) model$name),
      modified_at = sapply(models, function(model) model$modified_at),
      size = sapply(models, function(model) model$size),
      format = sapply(models, function(model) model$details$format),
      family = sapply(models, function(model) model$details$family),
      parameter_size = sapply(models, function(model) model$details$parameter_size),
      quantization_level = sapply(models, function(model) model$details$quantization_level)
    )
    
    return(model_info)
    
  } else {
    # Return NULL if no models are found
    return(NULL)
  }
}


#' Download a model from the Ollama API
#'
#' This function sends a request to the Ollama API to download a specified model 
#' from Ollama's large online library of models. 
#' 
#' @param .model The name of the model to download.
#' @param .ollama_server The base URL of the Ollama API (default is "http://localhost:11434").
#' @return NULL
#' @export
ollama_download_model <- function(.model, .ollama_server = "http://localhost:11434") {
  # Initialize a progress bar
  progress_bar <- cli::cli_progress_bar(auto_terminate = FALSE, type = "download")
  
  # Prepare the callback function for handling stream data
  callback_modeldownload_stream <- function(.stream, progress_bar) {
    line <- .stream
    line <- trimws(line)
    
    # Ignore empty lines
    if (nchar(line) == 0) {
      return(TRUE)
    }
    
    # Parse the JSON with error handling
    stream_content <- tryCatch(
      jsonlite::fromJSON(line),
      error = function(e) NULL
    )
    
    if (is.null(stream_content)) {
      return(TRUE)
    }
    
    if (!is.null(stream_content$error)) {
      stop("Ollama could not download the model: ", stream_content$error, call. = FALSE)
    }
    
    # Show a progress bar for the download 
    if (stringr::str_detect(stream_content$status, "pulling")) {
      if (!is.null(stream_content$total) && !is.null(stream_content$completed) &&
          stream_content$total > 0 && stream_content$completed >= 0) {
        # Update the progress bar
        cli::cli_progress_update(set = stream_content$completed,
                                 total = stream_content$total,
                                 id = progress_bar)
      }
    }
    TRUE
  }
  
  # Build and perform the request
  resp <- httr2::request(.ollama_server) |>
    httr2::req_url_path("/api/pull") |>
    httr2::req_body_json(list(name = .model)) |>
    ollama_req_error() |>
    httr2::req_perform_connection()
  on.exit(close(resp), add = TRUE)

  while (!httr2::resp_stream_is_complete(resp)) {
    for (line in httr2::resp_stream_lines(resp)) {
      callback_modeldownload_stream(line, progress_bar)
    }
  }
  
  cli::cli_progress_done(id = progress_bar)
  invisible(NULL)
}

#' Delete a model from the Ollama API
#'
#' This function sends a DELETE request to the Ollama API to remove a specified model.
#'
#' @param .model The name of the model to delete.
#' @param .ollama_server The base URL of the Ollama API (default is "http://localhost:11434").
#' @return NULL
#' @export
ollama_delete_model <- function(.model, .ollama_server = "http://localhost:11434") {
  

  # Perform DELETE request to remove the model
  httr2::request(.ollama_server) |>
    httr2::req_url_path_append("/api/delete") |>
    httr2::req_method("DELETE") |>
    httr2::req_body_json(list(name = .model)) |>
    httr2::req_error(body = function(resp) httr2::resp_body_json(resp)$error) |>
    httr2::req_perform()
  
  # Run ollama_list_models() to show available models after deletion
  warning(paste0("Model ", .model," deleted"))
  
  ollama_list_models(.ollama_server)
}



#' Ollama API Provider Function
#'
#' The `ollama()` function acts as an interface for interacting with local AI models via the Ollama API.
#' It integrates seamlessly with the main `tidyllm` verbs such as `chat()` and `embed()`.
#' 
#' Some functionalities, like `ollama_download_model()` or `ollama_list_models()`
#' are unique to the Ollama API and do not have a general verb counterpart. 
#' These functions can be only accessed directly.
#'
#' @param ... Parameters to be passed to the appropriate Ollama-specific function, 
#'   such as model configuration, input text, or API-specific options.
#' @param .called_from An internal argument specifying the verb (e.g., `chat`, `embed`) 
#'   the function is invoked from. This argument is automatically managed by `tidyllm` and 
#'   should not be set by the user.
#'
#' @return The result of the requested action:
#'   - For `chat()`: An updated `LLMMessage` object containing the model's response.
#'   - For `embed()`: A matrix where each column corresponds to an embedding.
#'
#' @details
#' Supported Verbs:
#' - **`chat()`**: Sends a message to an Ollama model and retrieves the model's response.
#' - **`embed()`**: Generates embeddings for input texts using an Ollama model.
#' - **`decide()`**: Answers closed questions with a local decision model (default `clef-flash`) through the System One endpoint of the server.
#' - **`send_batch()`**: Behaves different than the other `send_batch()` verbs since it immediately processes the answers
#' @export
ollama <- create_provider_function(
  .name = "ollama",
  chat = ollama_chat,
  build = ollama_build_chat_request,
  embed = ollama_embedding,
  send_batch = send_ollama_batch,
  decide = ollama_decide,
  list_models = ollama_list_models,
  .media = c("image"),
  .embed_media = c("image", "audio"),
  .decide_media = c("image")
)

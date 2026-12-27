testthat::skip_if_not_installed("httptest2")
library(httptest2)

test_that("mistral function constructs a correct request and dry runs it", {
  # Call mistral with .dry_run = TRUE and perform the dry run
  request <- llm_message("Write a poem about the Gallic Rooster") |> 
    chat(mistral,.dry_run = TRUE)
  
  dry_run <- request |>
    httr2::req_dry_run(redact_headers = TRUE, quiet = TRUE)
  
  # Check that the method is POST
  expect_equal(dry_run$method, "POST")
  
  # Check that the path is correct
  expect_equal(dry_run$path, "/v1/chat/completions")
  
  # Inspect headers
  headers <- dry_run$headers
  expect_type(headers, "list")
  
  # Check that the required headers are present
  expect_true("authorization" %in% names(headers))
  expect_true("content-type" %in% names(headers))
  
  # Check that the content-type is JSON
  expect_equal(headers$`content-type`, "application/json")
  
  # Now check the body content to ensure the JSON is constructed as expected
  body_json <- request$body |> jsonlite::toJSON() |> as.character()
  
  expected_json <- "{\"data\":{\"model\":[\"mistral-large-4\"],\"messages\":[{\"role\":[\"user\"],\"content\":[\"Write a poem about the Gallic Rooster\"]}],\"safe_prompt\":[false],\"temperature\":[0.7],\"top_p\":[1]},\"type\":[\"json\"],\"content_type\":[\"application/json\"],\"params\":{\"auto_unbox\":[true],\"digits\":[22],\"null\":[\"null\"]}}"
  # Check if the JSON matches the expected JSON
  expect_equal(body_json, expected_json)
})

test_that("mistral returns expected response",{ 
  with_mock_dir("mistral",expr = {
    
    # Store the current API key and set a dummy key if none exists
    if (Sys.getenv("MISTRAL_API_KEY") == "") {
      Sys.setenv(MISTRAL_API_KEY = "DUMMY_KEY_FOR_TESTING")
    }
    
    # Make sure the environment starts clean
    if (exists("mistral", envir = .tidyllm_rate_limit_env)) {
      .tidyllm_rate_limit_env[["mistral"]] <- NULL
    }
    
    llm <- llm_message("Hello, world")
    
    result <- mistral_chat(
      .llm = llm,
      .model = "mistral-large-latest",
      .max_tokens = 1024,
      .temperature = 0,
    )
    

    if (Sys.getenv("MISTRAL_API_KEY") == "DUMMY_KEY_FOR_TESTING") {
      Sys.setenv(MISTRAL_API_KEY = "")
    }
    
    # Assertions based on the message in the captured mock response
    expect_true(S7_inherits(result, LLMMessage))
    result_tbl <- as_tibble(result) 
    

    expect_equal(result_tbl$role[3], "assistant")
    
    # Now, check that the rate limit environment has been populated with correct values
    expect_true(exists("mistral", envir = .tidyllm_rate_limit_env))
    

  },simplify = FALSE)
  
})
 

test_that("mistral_embedding returns expected response", {
  with_mock_dir("mistral_embedding",expr = {
    
    # Store the current API key and set a dummy key if none exists
    if (Sys.getenv("MISTRAL_API_KEY") == "") {
      Sys.setenv(MISTRAL_API_KEY = "DUMMY_KEY_FOR_TESTING")
    }
    
    
    result <- c("It is not that I am mad, it is only that my head is different from yours",
                "A man can do as he wills, but not will as he wills",
                "Whereof one cannot speak, thereof one must be silent",
                "The limits of my language mean the limits of my world") |>
      mistral_embedding() 
    
    if (Sys.getenv("MISTRAL_API_KEY") == "DUMMY_KEY_FOR_TESTING") {
      Sys.setenv(MISTRAL_API_KEY = "")
    }
    
    # Test that the result is a tibble
    expect_s3_class(result, "tbl_df")
    
    # Test that the tibble has two columns: input and embeddings
    expect_named(result, c("input", "embeddings"))
    
    # Test that the input column contains the original input texts
    expect_equal(result$input, c("It is not that I am mad, it is only that my head is different from yours",
                                 "A man can do as he wills, but not will as he wills",
                                 "Whereof one cannot speak, thereof one must be silent",
                                 "The limits of my language mean the limits of my world"))
    
    
    purrr::walk(result$embeddings, function(embedding) {
      expect_equal(length(embedding), 1024)
    })
    
  },simplify = FALSE)
})

test_that("send_batch creates correct JSONL for batch requests", {
  # Generate batch of messages
  messages <- glue::glue("Write a haiku about {x}",
                         x = c("Mannheim", "Stuttgart", "Heidelberg")) |>
    purrr::map(llm_message)
  
  jsonl_lines <- send_batch(messages, mistral, .model = "mistral_large", .dry_run = TRUE)
  
  
  # Check that we have 3 lines (one for each request)
  expect_equal(length(jsonl_lines), 3)
  
  # Parse each line as JSON
  parsed_lines <- lapply(jsonl_lines, jsonlite::fromJSON)
  
  # Verify structure and content of each line
  purrr::iwalk(parsed_lines, function(x,y){
    expect_equal(x$custom_id, paste0("tidyllm_mistral_req_", y))
    expect_equal(x$method, "POST")
    expect_equal(x$url, "/v1/chat/completions")
    expect_equal(x$body$model, "mistral_large")
    expect_equal(x$body$messages$role, c("user"))
    expect_equal(x$body$messages$role[1], "user")
  })
  
  content_lines <- parsed_lines  |>
    purrr::map_chr(~.x$body$messages$content[1])
  
  expect_true(stringr::str_detect(content_lines[1],"Mannheim"))
  expect_true(stringr::str_detect(content_lines[2],"Stuttgart"))
  expect_true(stringr::str_detect(content_lines[3],"Heidelberg"))
})


test_that("mistral_split_content separates thinking from text chunks", {
  chunks <- list(
    list(type = "thinking", thinking = list(list(type = "text", text = "hmm ")), closed = TRUE),
    list(type = "text", text = "pong")
  )
  parts <- mistral_split_content(chunks)
  expect_identical(parts$text, "pong")
  expect_identical(parts$thinking, "hmm ")
  expect_identical(mistral_split_content("plain")$text, "plain")
  expect_null(mistral_split_content("plain")$thinking)
})

test_that("mistral parses a chunked blocking response to plain text", {
  body <- list(choices = list(list(message = list(role = "assistant", content = list(
    list(type = "thinking", thinking = list(list(type = "text", text = "hmm"))),
    list(type = "text", text = "pong"))))))
  api <- api_mistral(short_name = "mistral", long_name = "Mistral", api_key_env_var = "MISTRAL_API_KEY")
  expect_identical(parse_chat_response(api, body), "pong")
})

test_that("mistral chat sends .min_tokens as min_tokens in the request body", {
  request <- llm_message("Write a poem about the Gallic Rooster") |>
    chat(mistral(.min_tokens = 5, .dry_run = TRUE))

  expect_equal(request$body$data$min_tokens, 5)
})

test_that("mistral batch lines carry .min_tokens as min_tokens", {
  jsonl_lines <- send_batch(list(llm_message("Write a haiku about Mannheim")),
                            mistral(.min_tokens = 5),
                            .model = "mistral_large",
                            .dry_run = TRUE)

  parsed <- jsonlite::fromJSON(jsonl_lines[[1]])
  expect_equal(parsed$body$min_tokens, 5)
})

test_that("fetch_mistral_batch passes request options to check_mistral_batch", {
  captured <- NULL
  local_mocked_bindings(
    check_mistral_batch = function(...) {
      captured <<- list(...)
      tibble::tibble(status = "RUNNING")
    }
  )
  llms <- list(a = llm_message("Hello"))

  expect_error(
    fetch_mistral_batch(llms,
                        .batch_id = "batch_123",
                        .max_tries = 5,
                        .timeout = 120),
    "not completed"
  )
  expect_equal(captured$.batch_id, "batch_123")
  expect_equal(captured$.max_tries, 5)
  expect_equal(captured$.timeout, 120)
})

test_that("fetch_mistral_batch dry runs without network calls", {
  local_mocked_bindings(
    perform_generic_request = function(...) stop("network call")
  )
  llms <- list(a = llm_message("Hello"))

  request <- fetch_mistral_batch(llms,
                                 .batch_id = "batch_123",
                                 .dry_run = TRUE)

  expect_s3_class(request, "httr2_request")
  expect_equal(request$url, "https://api.mistral.ai/v1/batch/jobs/batch_123")
})

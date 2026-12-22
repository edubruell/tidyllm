# Offline checks for `send_ollama_batch()` and `ollama_download_model()` against a
# local webfakes server. Needs no Ollama, no model and no network beyond localhost.
#
#   Rscript -e 'devtools::load_all("."); source("local_tests/features/ollama_batch.R")'

source("local_tests/test_harness.R")

llt_suite("ollama_batch")

app <- webfakes::new_app()
app$use(webfakes::mw_json())
app$post("/api/chat", function(req, res) {
  text <- req$json$messages[[length(req$json$messages)]]$content
  if (grepl("slow", text) && is.null(res$locals$waited)) {
    res$locals$waited <- TRUE
    return(res$delay(3))
  }
  if (grepl("truncated", text)) {
    return(res$set_type("application/json")$send('{"model":"fake","mess'))
  }
  if (grepl("missing", text)) {
    return(res$set_status(404)$send_json(list(error = "model 'fake' not found"), auto_unbox = TRUE))
  }
  if (grepl("broken", text)) return(res$send_json(list(error = "boom"), auto_unbox = TRUE))
  res$send_json(list(
    model = "fake", created_at = "2026-12-22T00:00:00Z", done = TRUE,
    message = list(role = "assistant", content = paste("reply to", text)),
    prompt_eval_count = 1L, eval_count = 1L
  ), auto_unbox = TRUE)
})
app$post("/api/pull", function(req, res) {
  if (req$json$name == "unknown") {
    return(res$send('{"status":"pulling manifest"}\n{"error":"pull model manifest: file does not exist"}\n'))
  }
  if (req$json$name == "invalid") {
    return(res$set_status(400)$send_json(list(error = "invalid model name"), auto_unbox = TRUE))
  }
  res$send(paste0(
    '{"status":"pulling manifest"}\n',
    '{"status":"pulling abc","total":1000,"completed":500}\n',
    '{"status":"success"}\n'
  ))
})
server <- webfakes::new_app_process(app, opts = webfakes::server_opts(num_threads = 4))
url <- sub("/$", "", server$url())

llt_test("one timed-out request keeps the other replies and warns", {
  warned <- NULL
  result <- withCallingHandlers(
    send_ollama_batch(
      list(llm_message("first"), llm_message("slow"), llm_message("third")),
      .ollama_server = url, .timeout = 1
    ),
    warning = function(w) {
      warned <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  llt_expect_true(identical(get_reply(result[[1]]), "reply to first"), "first reply lost")
  llt_expect_true(inherits(result[[2]], "error"), "the slow element should hold the error")
  llt_expect_true(identical(get_reply(result[[3]]), "reply to third"), "third reply lost")
  llt_expect_true(grepl("1 of 3 requests failed", warned), "missing or wrong warning")
  llt_expect_true(identical(is.na(get_reply(result)), c(FALSE, TRUE, FALSE)),
                  "get_reply() on the list should give NA for the failure")
})

llt_test("unreadable replies keep the other replies and the names", {
  result <- suppressWarnings(send_ollama_batch(
    list(a = llm_message("first"), b = llm_message("truncated"), c = llm_message("broken")),
    .ollama_server = url
  ))
  llt_expect_true(identical(names(result), c("a", "b", "c")), "names lost")
  llt_expect_true(identical(get_reply(result[["a"]]), "reply to first"), "good reply lost")
  llt_expect_true(inherits(result[["b"]], "error") && inherits(result[["c"]], "error"),
                  "unreadable replies should hold their errors")
})

llt_test("without .timeout a slow request is waited for", {
  result <- send_ollama_batch(list(llm_message("slow")), .ollama_server = url)
  llt_expect_true(identical(get_reply(result[[1]]), "reply to slow"), "slow reply missing")
})

llt_test("a batch in which every request fails stops with the error", {
  result <- tryCatch(
    send_ollama_batch(list(llm_message("slow"), llm_message("slow")),
                      .ollama_server = url, .timeout = 1),
    error = function(e) e
  )
  llt_expect_true(inherits(result, "error"), "expected an error")
})

llt_test("ollama_download_model reads the progress stream to the end", {
  llt_expect_true(is.null(ollama_download_model("fake", .ollama_server = url)),
                  "expected NULL")
})

llt_test("HTTP errors carry Ollama's explanation", {
  result <- suppressWarnings(send_ollama_batch(
    list(llm_message("first"), llm_message("missing")), .ollama_server = url
  ))
  llt_expect_true(identical(get_reply(result[[1]]), "reply to first"), "good reply lost")
  llt_expect_true(grepl("404.*model 'fake' not found", conditionMessage(result[[2]])),
                  conditionMessage(result[[2]]))
})

llt_test("a failed download reports Ollama's reason", {
  fail <- function(model) {
    tryCatch(ollama_download_model(model, .ollama_server = url), error = conditionMessage)
  }
  llt_expect_true(grepl("file does not exist", fail("unknown")), "stream error not shown")
  llt_expect_true(grepl("400.*invalid model name", fail("invalid")), "HTTP error not shown")
})

server$stop()
llt_report()

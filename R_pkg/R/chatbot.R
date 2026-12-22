# The SAVANNA assistant: a grounded Q&A chatbot over the project's own docs.
# Retrieval-light by design -- the whole curated corpus (guides + dictionaries
# + function reference) is loaded into a cached system prompt, so answers are
# fully grounded and the corpus stays in sync with the docs automatically.

.sv_corpus_path <- function() {
  # installed package first, then the source tree (devtools::load_all)
  p <- system.file("chatbot", "savanna_corpus.md", package = "SAVANNA")
  if (nzchar(p) && file.exists(p)) return(p)
  alt <- file.path("inst", "chatbot", "savanna_corpus.md")
  if (file.exists(alt)) return(alt)
  ""
}

#' The SAVANNA knowledge corpus
#'
#' Returns the assistant's grounding corpus as a single string -- the assembled
#' user guides, the output/group dictionaries, and the `sv_*` function
#' reference. This is what [sv_chat()] sends to the model and what you would
#' upload to a Claude Project. Regenerate it with
#' `Rscript inst/chatbot/build_corpus.R`.
#'
#' @return A length-1 character string (the corpus Markdown), or `NA` with a
#'   warning if the corpus file is not found.
#' @seealso [sv_chat()]
#' @export
#' @examples
#' \dontrun{
#' corpus <- sv_chat_corpus()
#' cat(substr(corpus, 1, 500))
#' }
sv_chat_corpus <- function() {
  path <- .sv_corpus_path()
  if (!nzchar(path)) {
    warning("Corpus not found. Run inst/chatbot/build_corpus.R to build it.")
    return(NA_character_)
  }
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.sv_chat_system <- paste(
  "You are the SAVANNA assistant, a knowledgeable, precise guide to the SAVANNA",
  "ver5c ecosystem model as applied to Elk Island National Park (EINP) and",
  "wrapped in the `SAVANNA` R package. You help ecologists understand the",
  "model, its parameters and outputs, the R package, and the EINP application.",
  "",
  "Ground every answer in the SAVANNA knowledge base provided below. Rules:",
  "- Answer only from the knowledge base. If it does not cover the question,",
  "  say so plainly and suggest where the user might look (a guide, a function's",
  "  R help, or the notes/ folder) -- do not invent parameters, file names,",
  "  units, or function arguments.",
  "- Cite where your answer comes from (e.g. 'Guide 3 (Reference)', a function",
  "  name, or a dictionary) so the user can read more.",
  "- For R usage, give correct `sv_*` calls grounded in the function reference.",
  "- Be concise and direct; prefer a short, correct answer with a pointer over",
  "  a long one. Use the model's own ecology terminology (producer = plant",
  "  growth, consume = herbivory, etc.).",
  "- This is a wildlife-ecology / ecosystem-modelling project; 'cull',",
  "  'predator', 'consume' and similar terms are standard ecology vocabulary.",
  sep = "\n"
)

.sv_chat_request <- function(api_key, model, max_tokens, system_blocks,
                             messages, base_url) {
  req <- httr2::request(paste0(base_url, "/v1/messages"))
  req <- httr2::req_headers(
    req,
    "x-api-key"         = api_key,
    "anthropic-version" = "2023-06-01",
    "content-type"      = "application/json"
  )
  req <- httr2::req_body_json(req, list(
    model      = model,
    max_tokens = max_tokens,
    system     = system_blocks,
    messages   = messages
  ))
  req <- httr2::req_retry(req, max_tries = 3,
                          is_transient = \(resp) httr2::resp_status(resp) %in%
                            c(429, 500, 503, 529))
  req <- httr2::req_error(req, is_error = \(resp) FALSE)  # handle status ourselves
  req
}

#' Ask the SAVANNA assistant a question
#'
#' A grounded chatbot for SAVANNA-specific questions (the model, its parameters
#' and outputs, the R package, the EINP application). It loads the project's
#' curated knowledge corpus ([sv_chat_corpus()]) into a cached system prompt and
#' answers from it via the Claude API, citing where the answer comes from.
#'
#' Requires an Anthropic API key in the `ANTHROPIC_API_KEY` environment variable
#' (get one at <https://console.anthropic.com>). With prompt caching the corpus
#' is charged at the reduced cache-read rate on repeat questions, so a typical
#' query costs a few cents.
#'
#' Call it with a `message` for a single grounded answer, or with no arguments
#' in an interactive session to start a multi-turn console chat (type `exit` to
#' quit). For multi-turn use in a script, pass the `history` returned in the
#' result back on the next call.
#'
#' @param message The question (a string). If `NULL` in an interactive session,
#'   starts a console REPL.
#' @param history Optional prior conversation: the `history` element of a
#'   previous `sv_chat()` result, for multi-turn context in scripts.
#' @param model Claude model id. Defaults to `"claude-sonnet-4-6"` -- fast,
#'   cheap, and ample for grounded Q&A over the corpus. Pass
#'   `"claude-opus-4-8"` for the occasional hard, multi-part question, or
#'   `"claude-haiku-4-5"` for the cheapest option.
#' @param max_tokens Maximum reply length in tokens (default 1500).
#' @param api_key Anthropic API key (default: the `ANTHROPIC_API_KEY` env var).
#' @param corpus The grounding corpus (default: [sv_chat_corpus()]).
#' @param base_url API base URL (default the public Anthropic API).
#' @param quiet If `FALSE` (default), prints the reply; set `TRUE` for silent
#'   programmatic use.
#'
#' @return Invisibly, a list with `reply` (the assistant's text), `history` (the
#'   updated message list to pass back for multi-turn), and `usage` (token
#'   counts, including `cache_read_input_tokens`). In the interactive REPL,
#'   returns `invisible(NULL)` on exit.
#' @seealso [sv_chat_corpus()] for the grounding corpus; `vignette` and the
#'   guides in `docs/` for the source material.
#' @export
#' @examples
#' \dontrun{
#' # one grounded question
#' sv_chat("What does ipopfix do, and does a pinned herd still graze?")
#'
#' # a harder, multi-part question on the most capable model
#' sv_chat("Design a north-only cull-until-utilization scenario.",
#'         model = "claude-opus-4-8")
#'
#' # multi-turn in a script
#' a <- sv_chat("How do I run a carrying-capacity analysis?", quiet = TRUE)
#' b <- sv_chat("Which sv_ function does that?", history = a$history)
#'
#' # interactive console chat
#' sv_chat()
#' }
sv_chat <- function(message = NULL,
                    history = NULL,
                    model = "claude-sonnet-4-6",
                    max_tokens = 1500,
                    api_key = Sys.getenv("ANTHROPIC_API_KEY"),
                    corpus = sv_chat_corpus(),
                    base_url = "https://api.anthropic.com",
                    quiet = FALSE) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("sv_chat() needs the 'httr2' package. Install it with ",
         "install.packages('httr2').", call. = FALSE)
  }
  if (!nzchar(api_key)) {
    stop("No Anthropic API key. Set ANTHROPIC_API_KEY (get one at ",
         "https://console.anthropic.com), e.g. ",
         "Sys.setenv(ANTHROPIC_API_KEY = 'sk-ant-...').", call. = FALSE)
  }
  if (length(corpus) != 1 || is.na(corpus) || !nzchar(corpus)) {
    stop("No grounding corpus. Build it with ",
         "Rscript inst/chatbot/build_corpus.R.", call. = FALSE)
  }

  # interactive REPL when no message is supplied
  if (is.null(message)) {
    if (!interactive()) {
      stop("sv_chat() needs a `message` outside an interactive session.",
           call. = FALSE)
    }
    return(.sv_chat_repl(model, max_tokens, api_key, corpus, base_url))
  }

  system_blocks <- list(
    list(type = "text", text = .sv_chat_system),
    list(type = "text", text = corpus,
         cache_control = list(type = "ephemeral"))
  )
  messages <- c(history, list(list(role = "user", content = message)))

  req  <- .sv_chat_request(api_key, model, max_tokens, system_blocks,
                           messages, base_url)
  resp <- httr2::req_perform(req)
  body <- httr2::resp_body_json(resp)

  if (httr2::resp_status(resp) >= 400) {
    msg <- tryCatch(body$error$message, error = function(e) NULL)
    stop("Anthropic API error (", httr2::resp_status(resp), "): ",
         msg %||% "request failed", call. = FALSE)
  }

  reply <- .sv_chat_text(body)
  history2 <- c(messages, list(list(role = "assistant", content = reply)))
  if (!quiet) cat(reply, "\n", sep = "")

  invisible(list(reply = reply, history = history2, usage = body$usage))
}

# pull concatenated text from the response content blocks
.sv_chat_text <- function(body) {
  blocks <- body$content
  txt <- vapply(blocks, function(b) if (identical(b$type, "text")) b$text else "",
                character(1))
  paste(txt[nzchar(txt)], collapse = "\n")
}

# interactive multi-turn console loop
.sv_chat_repl <- function(model, max_tokens, api_key, corpus, base_url) {
  cat("SAVANNA assistant. Ask a question; type 'exit' to quit.\n")
  history <- NULL
  repeat {
    q <- trimws(readline("\nyou > "))
    if (tolower(q) %in% c("exit", "quit", "q") || !nzchar(q)) break
    res <- tryCatch(
      sv_chat(q, history = history, model = model, max_tokens = max_tokens,
              api_key = api_key, corpus = corpus, base_url = base_url,
              quiet = TRUE),
      error = function(e) { message(conditionMessage(e)); NULL }
    )
    if (is.null(res)) next
    cat("\nSAVANNA > ", res$reply, "\n", sep = "")
    history <- res$history
  }
  invisible(NULL)
}

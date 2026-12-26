synthetic_findings <- function() {
  n <- 24
  data <- data.frame(
    ID = rep(c("unshared-PK01", "unshared-PK02"), each = n),
    EVID = rep(c(1, 1, 1, rep(0, n - 3)), 2),
    MDV = rep(c(1, 1, 1, rep(0, n - 3)), 2),
    TIME = rep(seq_len(n) + 1580000, 2),
    AMT = 0, DV = c(rep(NA_real_, 3), rep(2, n - 3)), SS = 1,
    II = 1, STUDYID = "unshared-study", USUBJID = rep(c("A", "B"), each = n),
    NOTE = "unshared-private", DVID = "unshared-analyte"
  )
  pmxdchk::run_nmpk_checks(data, dataset = "unshared-file.csv")
}

model_answer <- function(id = "CORE-DOSE-001") {
  list(
    explanation = "Dose amounts need review.",
    hypothesis = "A mapping error is possible.",
    modeling_impact = "Exposure predictions could be affected.",
    next_step = "Compare the exposure log.",
    draft_query = "Please confirm the administered amount.",
    evidence_ids = list(id)
  )
}

chat_fixture <- function(answer = model_answer(), kind = "custom") {
  message <- list(role = "assistant", content = json_text(answer))
  if (kind == "ollama") {
    list(message = message, done = TRUE, done_reason = "stop")
  } else {
    list(choices = list(list(finish_reason = "stop", message = message)))
  }
}

mock_http <- function(value, code = 200) {
  httr2::response(
    status_code = code, headers = list(`content-type` = "application/json"),
    body = charToRaw(json_text(value))
  )
}

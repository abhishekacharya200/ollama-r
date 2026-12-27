library(testthat)
library(ollamar)

test_that("pull function works", {
    skip_if_not(test_connection(logical = TRUE), "Ollama server not available")

    # streaming is FALSE by default
    # wrong model
    expect_error(pull('WRONGMODEL'))

    # correct model
    result <- pull('llama3')
    expect_s3_class(result, "httr2_response")
    expect_equal(result$status_code, 200)
    expect_vector(result$body)

    expect_s3_class(result, "httr2_response")
    expect_s3_class(resp_process(result), "data.frame")
    expect_s3_class(resp_process(result, "df"), "data.frame")
    expect_type(resp_process(result, "text"), "character")
    expect_type(resp_process(result, "raw"), "character")
    expect_type(resp_process(result, "jsonlist"), "list")

    # streaming TRUE
    result <- pull('WRONGMODEL', stream = TRUE)
    expect_s3_class(result, "httr2_response")
    expect_equal(result$status_code, 200)
    expect_vector(result$body)

    # correct model
    result <- pull('snowflake-arctic-embed:22m', stream = TRUE)
    # streamed responses are chunked
    expect_true(httr2::resp_headers(result)$`Transfer-Encoding` == "chunked")
    expect_s3_class(result, "httr2_response")
    expect_equal(result$status_code, 200)
    expect_vector(result$body)

    expect_s3_class(result, "httr2_response")
    expect_s3_class(resp_process(result), "data.frame")
    expect_s3_class(resp_process(result, "df"), "data.frame")
    expect_type(resp_process(result, "text"), "character")
    expect_type(resp_process(result, "raw"), "character")
    expect_type(resp_process(result, "jsonlist"), "list")

    # insecure parameter
    expect_s3_class(pull('llama3', stream = FALSE, insecure = TRUE), "httr2_response")
    expect_s3_class(pull('llama3', stream = FALSE, insecure = FALSE), "httr2_response")
    expect_s3_class(pull('sdafd', stream = TRUE, insecure = TRUE), "httr2_response")
    expect_s3_class(pull('sdafd', stream = TRUE, insecure = FALSE), "httr2_response")

    delete("snowflake-arctic-embed:22m")

})

test_that("pull sends stream and insecure in the request body", {
    req_sent <- NULL
    local_mocked_bindings(req_perform = function(req, ...) {
        req_sent <<- req
        httr2::response(
            url = req$url,
            headers = list(`Content-Type` = "application/json"),
            body = charToRaw('{"status":"success"}')
        )
    }, .package = "httr2")

    result <- pull("llama3", insecure = TRUE)
    expect_false(req_sent$body$data$stream)
    expect_true(req_sent$body$data$insecure)
    expect_equal(resp_process(result, "df")$status, "success")
    expect_equal(resp_process(result, "text"), "success")
})

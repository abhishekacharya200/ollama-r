library(testthat)
library(ollamar)

test_that("push function works with basic input", {
    skip_if_not(test_connection(logical = TRUE), "Ollama server not available")

    # not allowed to push these models, so a non-streaming push fails
    expect_error(push("mattw/pygmalion:latest"))

    # wrong output type
    expect_error(push("mattw/pygmalion:latest", output = "abc"))

    models <- c("mattw/pygmalion:latest", "all-minilm:latest")
    streaming <- c(TRUE, FALSE)
    for (model in models) {
        for (stream in streaming) {
            if (!stream) {
                expect_error(push(model, stream = stream))
                next
            }
            resp <- push(model, stream = stream)
            # expect_s3_class(push(model, output = "resp"), "httr2_response")
            # expect_s3_class(push(model, output = "df"), "data.frame")
            # expect_type(push(model, output = "jsonlist"), "list")
            # expect_type(push(model, output = "raw"), "character")
            # expect_type(push(model, output = "text"), "character")

            # resp_process
            expect_s3_class(resp_process(resp, "resp"), "httr2_response")
            expect_s3_class(resp_process(resp, "df"), "data.frame")
            expect_type(resp_process(resp, "jsonlist"), "list")
            expect_type(resp_process(resp, "raw"), "character")
            expect_type(resp_process(resp, "text"), "character")
        }

    }
})

test_that("push sends stream and insecure in the request body", {
    req_sent <- NULL
    local_mocked_bindings(req_perform = function(req, ...) {
        req_sent <<- req
        httr2::response(
            url = req$url,
            headers = list(`Content-Type` = "application/json"),
            body = charToRaw('{"status":"success"}')
        )
    }, .package = "httr2")

    result <- push("user/model:latest", insecure = TRUE, output = "df")
    expect_false(req_sent$body$data$stream)
    expect_true(req_sent$body$data$insecure)
    expect_equal(result$status, "success")
    expect_equal(push("user/model:latest", output = "text"), "success")
})

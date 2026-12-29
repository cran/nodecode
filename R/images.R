#' Generate Images with Nodecode Image v1
#'
#' Calls `POST /v1/images/generations` using Image v1 ([NODECODE_MODEL_IMAGE_V1])
#' by default, and provides helpers to decode base64 image data into raw bytes
#' or write an image to an explicit file path.
#'
#' @param client A [nodecode_client()] instance.
#' @param prompt Character scalar image generation prompt.
#' @param model Character scalar model ID (defaults to [NODECODE_MODEL_IMAGE_V1]).
#' @param n Optional integer number of images to generate.
#' @param size Optional image dimensions string (for example `"1024x1024"`).
#' @param response_format Character scalar `"b64_json"` (default) or `"url"`.
#' @param quality Optional quality setting string.
#' @param style Optional style setting string.
#' @param response A `"nodecode_image_response"` object returned by
#'   `nodecode_image()`.
#' @param index Integer scalar 1-based image index (default `1L`).
#' @param path Character scalar destination file path to write raw image bytes.
#'
#' @return
#' - `nodecode_image()`: An object of S3 class `"nodecode_image_response"`.
#' - `nodecode_decode_image()`: A `raw` vector of decoded image bytes.
#' - `nodecode_save_image()`: Invisibly returns `path`.
#' @export
#' @examples
#' png_b64 <- paste0(
#'   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk",
#'   "+A8AAQUBAScY42YAAAAASUVORK5CYII="
#' )
#' mock_client <- nodecode_client(
#'   api_key = "test",
#'   transport = function(req) {
#'     list(
#'       status = 200L,
#'       headers = list(),
#'       body = charToRaw(sprintf('{"created":1,"data":[{"b64_json":"%s"}]}', png_b64))
#'     )
#'   }
#' )
#' img <- nodecode_image(mock_client, "minimal geometric mark")
#' bytes <- nodecode_decode_image(img)
#' length(bytes)
nodecode_image <- function(client,
                           prompt,
                           model = NODECODE_MODEL_IMAGE_V1,
                           n = NULL,
                           size = NULL,
                           response_format = "b64_json",
                           quality = NULL,
                           style = NULL) {
  prompt <- trimws(as_scalar_chr(prompt, ""))
  if (!nzchar(prompt)) {
    stop("`prompt` must be a non-empty character scalar.", call. = FALSE)
  }
  payload <- list(
    model = if (nzchar(as_scalar_chr(model, ""))) model else NODECODE_MODEL_IMAGE_V1,
    prompt = prompt,
    response_format = if (nzchar(as_scalar_chr(response_format, ""))) response_format else "b64_json"
  )
  if (!is.null(n)) payload$n <- as.integer(n)
  if (!is.null(size)) payload$size <- as_scalar_chr(size)
  if (!is.null(quality)) payload$quality <- as_scalar_chr(quality)
  if (!is.null(style)) payload$style <- as_scalar_chr(style)

  raw <- client_request_json(client, "POST", "/images/generations", payload = payload)
  structure(
    list(
      created = as_scalar_int(raw$created, NA_integer_),
      data = if (is.list(raw$data)) raw$data else list(),
      raw = raw
    ),
    class = "nodecode_image_response"
  )
}

#' @rdname nodecode_image
#' @export
nodecode_decode_image <- function(response, index = 1L) {
  if (!inherits(response, "nodecode_image_response")) {
    stop("`response` must be a `nodecode_image_response`.", call. = FALSE)
  }
  index <- as.integer(index)
  if (length(response$data) < index || index < 1L) {
    stop("`index` is out of range for `response$data`.", call. = FALSE)
  }
  b64 <- as_scalar_chr(response$data[[index]]$b64_json, "")
  if (!nzchar(b64)) {
    stop("Image entry does not contain `b64_json` data.", call. = FALSE)
  }
  jsonlite::base64_dec(b64)
}

#' @rdname nodecode_image
#' @export
nodecode_save_image <- function(response, path, index = 1L) {
  path <- as_scalar_chr(path, "")
  if (!nzchar(path)) {
    stop("`path` must be a non-empty character scalar.", call. = FALSE)
  }
  bytes <- nodecode_decode_image(response, index = index)
  writeBin(bytes, con = path)
  invisible(path)
}

#' @export
print.nodecode_image_response <- function(x, ...) {
  cat("<nodecode_image_response> images=", length(x$data), "\n", sep = "")
  invisible(x)
}

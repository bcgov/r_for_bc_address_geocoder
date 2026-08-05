# Copyright 2026 Province of British Columbia
# 
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
# 
# http://www.apache.org/licenses/LICENSE-2.0
# 
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.

#' Download Geocoding Job Results
#'
#' Downloads the completed results of a BC Address Geocoder batch job and
#' writes them to a local CSV file.
#'
#' @param status A job status response returned by `wait_for_job()`.
#'
#' @param output_file Character string. Path to the file where results will
#'   be saved (e.g., `"results.csv"`).
#'
#' @return Invisibly returns `output_file`.
#'
#' @details
#' The function obtains the result file URL from the output_file_url
#' field of the job status response and downloads the result file using
#' API key authentication.
#'
#' The downloaded file is written using `writeBin()` without modification.
#'
#' @seealso
#' \code{\link{submit_job}}, \code{\link{wait_for_job}}
#'
#' @examples
#' \dontrun{
#' job_id <- submit_job("addresses.csv")
#' status <- wait_for_job(job_id)
#' download_results(status, "results.csv")
#' }
#'
#' @export
#'
download_results <- function(status,
                             output_file) {
  
  url <- status$output_file_url
  
  if (is.null(url) || !nzchar(url)) {
    stop("Job completed but output_file_url is missing.")
  }
  
  ## Add if the API can return a relative output_file_url, convert it to an absolute URL.
  # if (startsWith(url, "/")) {
  #   url <- paste0(
  #     sub("/batch/jobs.*$", "", .geocoder$service_url),
  #     url
  #   )
  # }
  
  raw <- httr2::request(url) |>
    httr2::req_headers(apikey = .geocoder$api_key) |>
    httr2::req_timeout(120) |>
    httr2::req_perform() |>
    httr2::resp_body_raw()
  
  writeBin(raw, output_file)
  
  invisible(output_file)
}
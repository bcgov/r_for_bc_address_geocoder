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


#' Wait for a Geocoding Job to Complete
#'
#' Polls the BC Address Geocoder batch service until a submitted job reaches
#' a completed state or a timeout is exceeded.
#'
#' This function repeatedly checks job status at a specified interval and
#' blocks execution until the job completes or fails.
#'
#' @param job_id Character string. The geocoder job ID returned by
#'   `submit_job()`.
#'
#' @param timeout Numeric. Maximum time in seconds to wait for job completion.
#'   Defaults to 600 seconds (10 minutes).
#'   
#' @param poll_interval Numeric. Number of seconds to wait between requests
#'  to check the status of the geocoding job. Defaults to 5 seconds.
#'
#' @return Invisibly returns the job `status` once the job reaches
#'   `"completed"` status.
#'
#' @details
#' The function polls the endpoint:
#' \code{jobs/{job_id}}
#' 
#' at intervals specified by `poll_interval`.
#'
#' The function stops with an error if:
#' \itemize{
#'   \item the job status is `"failed"` or `"terminated"`, or
#'   \item the elapsed time exceeds `timeout`.
#' }
#'
#' @section Status behaviour:
#' The loop exits when the job reaches one of the following terminal states:
#' \itemize{
#'   \item `status == "completed"` (success)
#'   \item `status == "failed"` (error)
#'   \item `status == "terminated"` (error)
#' }
#'
#' @seealso
#' \code{\link{submit_job}}, \code{\link{geocoder_request}}
#'
#' @examples
#' \dontrun{
#' job_id <- submit_job("addresses.csv")
#' status <- wait_for_job(job_id)
#' }
#'
#' @export
#'
wait_for_job <- function(job_id,
                         timeout = 600,
                         poll_interval = 5) {
  
  start <- Sys.time()
  
  status_init <- ""
  repeat {
    
    #log_message("Checking status of job %s", job_id)
    
    status <- geocoder_request(as.character(job_id)) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
    
    job_status <- tolower(status$status %||% "")
    
    if(job_status != status_init) {
      log_message(
        "Job %s status: %s",
        job_id,
        job_status
      )
      status_init <- job_status
    }
    
    if (job_status == "completed")
      return(invisible(status))
    
    if (job_status %in% c("failed", "terminated"))
      stop("Job ", job_id, " did not complete successfully. Job status: ", job_status)
    
    elapsed <- as.numeric(
      difftime(Sys.time(), start, units = "secs")
    )
    
    if (elapsed > timeout)
      stop("Job ", job_id, " timed out. Job status: ", job_status)
    
    Sys.sleep(max(1, poll_interval))
    
  }
}

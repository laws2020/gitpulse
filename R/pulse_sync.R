#' Sync Local Pulse Data to GitHub
#'
#' This function stages the data snapshots, commits them with a timestamp,
#' and pushes the changes to the remote repository.
#'
#' @param repo_path Path to the local git repository. Defaults to current directory.
#' @export
pulse_sync <- function(repo_path = ".") {

  # Check if there are actually changes to commit
  status <- gert::git_status(repo = repo_path)

  if (nrow(status) == 0) {
    message("gitpulse: No new data to sync.")
    return(invisible(FALSE))
  }

  message("gitpulse: Staging and committing new snapshots...")

  # Stage the data-raw folder where Parquet files live
  gert::git_add("data-raw/", repo = repo_path)

  # Commit with a clean message
  gert::git_commit(
    message = paste("gitpulse sync:", Sys.Date()),
    repo = repo_path
  )

  # Push to GitHub
  gert::git_push(repo = repo_path)

  message("gitpulse: Remote sync complete!")
  return(invisible(TRUE))
}

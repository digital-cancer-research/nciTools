# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Save Processed NCI Thesaurus to a Database
#'
#' @description
#' Saves processed NCI Thesaurus (NCIt) data to a database
#' using an existing DBI database connection.
#'
#' @param thesaurus_processed A named list containing the processed
#'   NCI Thesaurus data, typically returned by [processThesaurus()].
#'   The list must contain `thesaurus`, `parents`, and `synonyms`
#'   data frames.
#'
#' @param db_connection An active DBI database connection,
#'   typically to a SQLite database.
#'
#' @return
#' Returns `NULL` invisibly.
#'
#' @details
#' The function creates or overwrites three database tables:
#'
#' \describe{
#'   \item{thesaurus_flat}{
#'     Processed NCIt concepts, with the `parents`, `synonyms`,
#'     and `semantic_type` list-columns converted to
#'     pipe-delimited character strings.
#'   }
#'   \item{parents}{
#'     Parent-child relationships, with one row per relationship.
#'   }
#'   \item{synonyms}{
#'     Concept synonyms, with one row per concept-synonym relationship.
#'   }
#' }
#'
#' Existing tables with these names are overwritten.
#'
#' The database connection remains open after the function completes.
#' The caller is responsible for closing the connection.
#'
#' @examples
#' \dontrun{
#' NCIt_raw <- downloadThesaurus()
#' thesaurus <- processThesaurus(NCIt = NCIt_raw)
#'
#' db_path <- tempfile(fileext = ".sqlite")
#' con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
#'
#' saveThesaurus(
#'   thesaurus_processed = thesaurus,
#'   db_connection = con
#' )
#' }
#'
#' @seealso [processThesaurus()]
#' @export
saveThesaurus = function(thesaurus_processed, db_connection) {
  ## flatten list-columns in the thesaurus
  thesaurus_flat <- thesaurus_processed$thesaurus |>
    dplyr::mutate(
      across(c(parents, synonyms, semantic_type), ~ purrr::map_chr(., ~ paste(., collapse = "|")))
    )

  parents = thesaurus_processed$parents
  synonyms = thesaurus_processed$synonyms

  ## write tables to DB
  DBI::dbWriteTable(conn = db_connection,name = "thesaurus_flat", thesaurus_flat , overwrite=TRUE)
  DBI::dbWriteTable(conn = db_connection,name = "parents", parents , overwrite=TRUE)
  DBI::dbWriteTable(conn = db_connection,name = "synonyms", synonyms , overwrite=TRUE)

  invisible(NULL)
}

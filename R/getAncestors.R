# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Retrieve Ancestors of NCI Thesaurus Concepts
#'
#' @description
#' Retrieves the ancestors of one or more NCI Thesaurus (NCIt)
#' concepts by recursively traversing parent-child relationships
#' stored in a database.
#'
#' @param codes A character vector of NCIt concept codes for which
#'   ancestors should be retrieved.
#'
#' @param db_connection An active DBI database connection containing
#'   the `parents` and `thesaurus_flat` tables, typically populated
#'   using [saveThesaurus()].
#'
#' @return
#' A data frame containing:
#' \describe{
#'   \item{code}{NCIt concept code.}
#'   \item{PT}{Preferred term for the concept.}
#'   \item{distance}{Number of parent-child relationships separating
#'     the concept from the starting concept.}
#' }
#'
#' Starting concepts are included with `distance = 0`, provided
#' they are present in the `parents` table.
#' Direct parents have `distance = 1`, grandparents have
#' `distance = 2`, and so on.
#'
#' @details
#' The function uses a recursive SQL Common Table Expression (CTE)
#' to traverse the NCIt hierarchy upwards.
#'
#' Parent-child relationships are obtained from the `parents`
#' table, while concept codes and preferred terms are retrieved
#' from `thesaurus_flat`.
#'
#' Results are ordered by distance from the starting concepts.
#' A concept may appear more than once if it can be reached
#' through multiple hierarchical paths with different distances.
#'
#' Only concepts present in `thesaurus_flat` are returned.
#'
#' @examples
#' \dontrun{
#' # Connect to a database containing processed NCIt data
#' con <- DBI::dbConnect(
#'   RSQLite::SQLite(),
#'   "thesaurus.sqlite"
#' )
#'
#' ancestors <- getAncestors(
#'   codes = "C2955",
#'   db_connection = con
#' )
#'
#' head(ancestors)
#'
#' DBI::dbDisconnect(con)
#' }
#'
#' @seealso [getDescendants()], [saveThesaurus()]
#'
#' @export
getAncestors <- function(codes, db_connection) {
  # formatted_codes = sprintf('"%s"', codes) |>
  #   toString()

  ## recursive SQL query on parents table...
  ## include a measure of distance from input codes
  # query <- 'WITH RECURSIVE ancestors AS (
  #   SELECT code AS a, 0 AS distance
  #   FROM parents
  #   WHERE code IN (%s)
  #   UNION ALL
  #   SELECT parents.parents, ancestors.distance + 1
  #   FROM ancestors
  #   JOIN parents ON ancestors.a = parents.code
  # )   SELECT DISTINCT tf.code, tf.PT, distance FROM ancestors anc INNER JOIN thesaurus_flat tf ON anc.a = tf.code ORDER BY distance;' |>
  #   sprintf( formatted_codes)

  query <- 'WITH RECURSIVE ancestors AS (
    SELECT code AS a, 0 AS distance
    FROM parents
    WHERE code IN ($1)

    UNION ALL

    SELECT parents.parents, ancestors.distance + 1
    FROM ancestors
    JOIN parents ON ancestors.a = parents.code
    )
    SELECT DISTINCT tf.code, tf.PT, distance
    FROM ancestors anc
    INNER JOIN thesaurus_flat tf ON anc.a = tf.code
    ORDER BY distance;'

  # ancestors = DBI::dbGetQuery(db_connection, statement = query)
  ancestors = DBI::dbGetQuery(
    conn = db_connection,
    statement = query,
    params = list(codes)
  )

  return(ancestors)
}

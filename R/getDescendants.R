# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Retrieve Descendants of NCI Thesaurus Concepts
#'
#' @description
#' Retrieves the descendants of one or more NCI Thesaurus (NCIt)
#' concepts by recursively traversing parent-child relationships
#' stored in a database.
#'
#' @param codes A character vector of NCIt concept codes for which
#'   descendants should be retrieved.
#'
#' @param db_connection An active DBI database connection containing
#'   the `parents` and `thesaurus_flat` tables, typically created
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
#' The starting concepts are included with `distance = 0`.
#' Direct children have `distance = 1`, grandchildren have
#' `distance = 2`, and so on.
#'
#' @details
#' The function uses a recursive SQL Common Table Expression (CTE)
#' to traverse the NCIt hierarchy.
#'
#' Parent-child relationships are obtained from the `parents`
#' table, while concept codes and preferred terms are retrieved
#' from `thesaurus_flat`.
#'
#' Results are ordered by distance from the starting concepts.
#' A concept may appear more than once if it can be reached
#' through multiple hierarchical paths with different distances.
#'
#' @examples
#' \dontrun{
#' # Assuming a database containing processed NCIt data
#' con <- DBI::dbConnect(
#'   RSQLite::SQLite(),
#'   "thesaurus.sqlite"
#' )
#'
#' descendants <- getDescendants(
#'   codes = "C2955",
#'   db_connection = con
#' )
#'
#' head(descendants)
#'
#' DBI::dbDisconnect(con)
#' }
#'
#' @seealso [getAncestors()], [saveThesaurus()]
#'
#' @export
getDescendants <- function(codes, db_connection) {
  # formatted_codes = sprintf('"%s"', codes) |>
  #   toString()
  #
  # query <- 'WITH RECURSIVE children AS (
  #   -- Base Case: Start with given parent codes
  #   SELECT code AS c, 0 AS distance
  #   FROM parents
  #   WHERE code IN (%s)
  #
  #   UNION ALL
  #
  #   -- Recursive Case: Find children of current level
  #   SELECT p.code, ch.distance + 1
  #   FROM children ch
  #   JOIN parents p ON ch.c = p.parents  -- Link child (code) to parent (parents)
  # )
  # SELECT DISTINCT tf.code, tf.PT, ch.distance
  # FROM children ch
  # LEFT JOIN thesaurus_flat tf ON ch.c = tf.code
  # ORDER BY ch.distance;' |>
  #   sprintf( formatted_codes)
  #
  # descendants = DBI::dbGetQuery(db_connection, statement = query)

  ## parameterised query
  query = 'WITH RECURSIVE children AS (
        SELECT code AS c, 0 AS distance
        FROM parents
        WHERE code IN ($1)

        UNION ALL

        SELECT p.code, ch.distance + 1
        FROM children ch
        JOIN parents p ON ch.c = p.parents
    )
    SELECT DISTINCT tf.code, tf.PT, ch.distance
    FROM children ch
    LEFT JOIN thesaurus_flat tf ON ch.c = tf.code
    ORDER BY ch.distance;'

  descendants = DBI::dbGetQuery(conn = db_connection, statement = query, params = list(codes))

  return(descendants)
}

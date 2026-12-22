# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Retrieve NCI Thesaurus Concept Relationships
#'
#' @description
#' Retrieves relationships associated with an NCI Thesaurus (NCIt)
#' concept using the NCI Enterprise Vocabulary Services (EVS)
#' REST API.
#'
#' @param code A character string containing the NCIt concept code
#'   for which relationships should be retrieved.
#'
#' @param include_what A character string specifying the type of
#'   relationships to retrieve. Supported options are:
#'   \describe{
#'     \item{roles}{Roles associated with the concept.}
#'     \item{inverseRoles}{Inverse roles associated with the concept.}
#'     \item{associations}{Associations involving the concept.}
#'     \item{inverseAssociations}{Inverse associations involving
#'       the concept.}
#'   }
#'
#' @return
#' A data frame containing the requested relationships.
#'
#' Each row represents a relationship returned by the API.
#' Columns depend on the relationship type and API response,
#' and may include:
#' \describe{
#'   \item{type}{Type of relationship.}
#'   \item{relatedCode}{NCIt code of the related concept.}
#' }
#'
#' Returns `NULL` if the requested relationship field is absent
#' or `NULL` in the API response.
#'
#' @details
#' The function queries the NCI EVS REST API using the
#' `/api/v1/concept/ncit/search` endpoint.
#'
#' The supplied concept code is used as the search term,
#' with the search type set to `match` and the page size set to 1.
#'
#' The requested relationship data are extracted from the first
#' concept returned by the API and converted into a data frame.
#'
#' The function requires an internet connection.
#'
#' @examples
#' \dontrun{
#' relationships <- getNCIt_relationships(
#'   code = "C98365",
#'   include_what = "inverseRoles"
#' )
#'
#' if (!is.null(relationships)) {
#'   head(relationships)
#' }
#' }
#'
#' @seealso
#' \url{https://evsexplore.semantics.cancer.gov/evsexplore/evsapi}
#'
#' \url{https://github.com/NCIEVS/evsrestapi-client-SDK/blob/main/doc/INCLUDE.md}
#'
#' @export
getNCIt_relationships <- function(code, include_what) {
  ## Validate relationship type
  valid_types <- c("roles", "inverseRoles", "associations", "inverseAssociations")

  if (
    !is.character(include_what) ||
    length(include_what) != 1L ||
    is.na(include_what) ||
    !include_what %in% valid_types
    ) {stop(
      "Invalid 'include_what'. Must be one of: ",
      paste(valid_types, collapse = ", "),
      call. = FALSE)
  }


  ## set base parameters for querying NCI thesaurus API endpoint
  base_url <- 'https://api-evsrest.nci.nih.gov'
  endpoint <- "/api/v1/concept/ncit/search"
  evs_url <- paste0(base_url, endpoint)

  query_params <- list(
    term = code,
    type = "match",
    include = include_what,    ## only options allowed are c('roles', 'inverseRoles', 'associations', 'inverseAssociations')
    pageSize = 1
  )

  # Make the GET request with query parameters
  response <- httr::GET(evs_url, query = query_params)
  httr::stop_for_status(response)
  # Parse the response content
  content <- httr::content(response, "parsed")

  ## content is a named list
  ## subset it based on the include_what argument

  result = content$concepts[[1]][[include_what]]

  if(!is.null(result)) {
    dataframe = result |>
      tibble::tibble() |>
      tidyr::unnest_wider(result) |>
      # dplyr::filter(relatedCode != 'C36347') |>          ## NCIt erroneously includes many Gene_Mutant_Encodes_Gene_Product_Sequence_Variation relationships to t(8;14)(q24;q11)
      as.data.frame()

    return(dataframe)
  }  else return(result)

}

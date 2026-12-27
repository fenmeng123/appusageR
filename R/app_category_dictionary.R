#' Two-level app category dictionary with unresolved app identities
#'
#' Dictionary 2.2.9 assigns functional labels to 166 previously unresolved
#' entries. The dictionary and package have separate versions.
#'
#' @format A base data frame with 28,088 rows and five character columns:
#' \describe{
#'   \item{App_Name}{Original app display name.}
#'   \item{App_Name_Repaired}{Manually repaired app display name; may be missing.}
#'   \item{App_UUID}{Source app identity, matched against Android package names.
#'     This legacy column name does not represent a participant UUID.}
#'   \item{Level_1_Category}{One of 14 parent categories.}
#'   \item{Level_2_Category}{One of 31 functional categories, or \code{Unclassified}.}
#' }
#' @details
#' The taxonomy is informed by Uses and Gratifications theory and classifies app
#' functions. Its broad theoretical orientations are nonexclusive interpretations,
#' not a third coded level or an observation of an individual user's motives.
#'
#' The first 11,849 rows retain the original names, package keys and row order
#' of v1.0.0. The extension contains 16,239 saved name and alias rows
#' for 14,118 additional app identities. Dictionary 2.0.0 assigned functional
#' labels to 1,925 of them. Dictionary 2.0.1 subsequently classified 2,786
#' name and alias rows, and dictionary 2.0.2 classified a further 449.
#' Dictionary 2.0.3 classified 21 additional rows across 19 package keys.
#' Dictionary 2.0.4 classified 527 additional rows across 373 package keys.
#' Dictionary 2.0.5 classified 1,017 additional rows across 883 package keys.
#' Dictionary 2.1.0 classified 2,101 additional rows across 1,955 package keys.
#' Dictionary 2.1.1 classified 75 additional rows across 38 package keys.
#' Nine rows passed further review and four followed package-specific decisions.
#' For 31 apps with only one functional category pair across exact name
#' matches, the maintainer carried that pair forward to the named entry and
#' its package-only entry. These assignments do not verify product identity.
#' Dictionary 2.1.2 corrected three entries in the original 11,849 rows.
#' Dictionary 2.1.3 distinguished OnePlus hotspot settings from the community
#' app when only the display name was available.
#' Dictionary 2.1.4 replaced one repaired name, cleared three unverified
#' repaired names and applied three category pairs chosen by the maintainer.
#' These changes resolved seven differences between package and name-only
#' matches. Ambiguous names still require a package key for disambiguation.
#'
#' Dictionary 2.2.0 assigned functional labels to 2,140 more rows and moved
#' \code{Unclassified} to \code{Utilities and Tools}. It also corrected 202
#' existing functional mappings and revised 7 repaired names.
#'
#' Dictionary 2.2.1 assigned functional labels to 1,192 more rows and
#' corrected three existing labels. Dictionary 2.2.2 classified a further
#' 27 rows across 26 package keys. Dictionary 2.2.3 classified 42 more
#' rows across 40 package keys and corrected 36 existing labels.
#' Dictionary 2.2.4 classified a further 87 rows across 49 package keys.
#' Dictionary 2.2.5 classified 61 more rows across 30 package keys.
#' Dictionary 2.2.6 classified 78 rows across 70 package keys.
#' Dictionary 2.2.7 classified 45 rows across 35 package keys.
#' Dictionary 2.2.8 classified 313 rows across 313 package keys.
#' Dictionary 2.2.9 classified 166 rows across 166 package keys.
#' The remaining 2,467 rows across 2,396
#' package keys retain \code{Utilities and Tools / Unclassified}.
#' Exclude this pair when counting identified tool use. A match to this
#' pair records an unresolved identity. Missing and conflicting matches
#' retain their own match statuses.
#'
#' 15 reused package keys carry different mappings for documented names.
#' Exact names distinguish those records. A missing or unrecognized name
#' leaves the package pending under the matcher's existing conflict
#' abstention. Evidence, confidence ratings, review IDs, and usage statistics
#' are deliberately excluded from the five-column public dataset. This
#' extension does not constitute new reliability or validity evidence for the
#' original working manuscript.
#'
#' The \code{dictionary_provenance} attribute records the version, parent mapping
#' version, source basename, SHA-256, approval scope, and conversion contract.
#' Original workbooks and participant-level validation data are not included.
#'
#' This bundled snapshot is redistributed under GPL-3, the package's license.
#' Copyright holder and lead compiler: Kunru Song. Xin Jin and Changshu Zhang
#' assisted with compilation. These roles do not change the dataset or its
#' version. See the installed \file{COPYRIGHTS} file for dictionary attribution.
#' @source Corrected \code{apptyp_dictionary_v261013.xlsx}, \code{Sheet1},
#' approved 2026-10-12, plus the maintainer-approved independent-review snapshot
#' extension of 2026-10-19 and the subsequent row-level functional reviews through 2.2.9.
#' Historical date-form identifiers remain provenance
#' aliases. The installed \file{DICTIONARY_VERSIONING.md} defines the independent
#' major/minor/patch policy: existing-identity fixes, new identities, and taxonomy
#' changes have separate increment levels. Version metadata does not add columns.
#' @references Wang, Z., Jin, X., Zhang, C., Zhang, J., Zheng, H., Hu, Q.,
#' and Song, K. (2026). \emph{Development and initial validation of a smartphone
#' app taxonomy informed by uses and gratifications theory}. Working manuscript.
#' @seealso [add_app_categories()], [read_app_category_dictionary()]
#' @examples
#' data("app_category_dictionary", package = "appusageR")
#' attr(app_category_dictionary, "dictionary_provenance")$dictionary_version
#' head(unique(app_category_dictionary$Level_1_Category))
#' @keywords datasets
"app_category_dictionary"

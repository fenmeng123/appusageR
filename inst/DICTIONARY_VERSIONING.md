# App category dictionary version policy

Approved 2026-10-19. Dictionary versions use `MAJOR.MINOR.PATCH` independently
of the appusageR software version and scientific output schema.

| Increment | Trigger | Example |
|---|---|---|
| PATCH | Classify unresolved entries, correct labels or revise rows without introducing a new app identity or changing the taxonomy | 2.0.1 -> 2.0.2 |
| MINOR | Add one or more app identities never represented in the dictionary, keeping the taxonomy unchanged | 2.0.1 -> 2.1.0 |
| MAJOR | Change the classification framework, label vocabulary, category definitions or L1/L2 parent relationships; this includes adding Others / Unclassified | 1.0.0 -> 2.0.0 |

Use the highest applicable increment once per approved release. Increment by one;
reset PATCH to zero on MINOR, and reset both MINOR and PATCH to zero on MAJOR.
Thus, 2.2.0 is the next minor release after 2.1.x, rather than a skipped increment
from 2.0.1. Adding an alias row for an already represented identity is a PATCH,
whereas adding a genuinely new app is a MINOR even if its initial label is
Unclassified. Changing an app's assignment among existing category
pairs is a PATCH; changing what the categories mean or how they relate is a
MAJOR. Dataset cleanup must not erase source provenance, and a released snapshot
must never be overwritten under the same version.

## Version ledger

| Dictionary version | Former identifier | Content |
|---|---|---|
| v1.0.0 | v261013 | Corrected manual dictionary: 11,849 rows, 14 L1 / 31 L2 functional labels |
| 2.0.0 | v261019 | 28,088 rows; adds the operational Others / Unclassified pair and the maintainer-approved identity extension |
| 2.0.1 | — | Assigns functional labels to 2,786 existing rows across 2,402 keys. The provisional pair covers 9,794 identities (10,808 rows). |
| 2.0.2 | — | Assigns functional labels to 449 existing rows across 391 keys. The provisional pair covers 9,405 identities (10,359 rows). |
| 2.0.3 | — | Assigns functional labels to 21 existing rows across 19 keys. The provisional pair covers 9,386 identities (10,338 rows). |
| 2.0.4 | — | Assigns functional labels to 527 existing rows across 373 keys. The provisional pair covers 9,036 identities (9,811 rows). |
| 2.0.5 | — | Assigns functional labels to 1,017 existing rows across 883 keys. The provisional pair covers 8,155 identities (8,794 rows). |
| 2.1.0 | — | The maintainer designated 2.1.0 to mark completion of primary review for 5,739 existing rows. The set of app identities and the taxonomy are unchanged. Assigns functional labels to 2,101 existing rows across 1,955 keys. The provisional pair covers 6,208 identities (6,693 rows). |
| 2.1.1 | — | Assigns functional labels to 75 existing rows across 38 keys. Nine rows passed further review, four follow package-specific decisions, and 62 carry forward the sole functional pair for an exact name and its package-only entry. The provisional pair covers 6,170 identities (6,618 rows). |
| 2.1.2 | — | Corrects the functional category pairs for three existing entries and the repaired names of two of them. Original names, package keys, taxonomy and the 6,618 provisional rows are unchanged. |
| 2.1.3 | — | Corrects the repaired name and category pair of the OnePlus Wi-Fi hotspot settings component. A name-only query for the OnePlus community now returns Social Networks. |
| 2.1.4 | — | Replaces one repaired name, clears three unverified repaired names and applies three category pairs chosen by the maintainer. Resolves seven differences between package and name-only lookups without changing matching rules. |
| 2.2.0 | — | Reviewed 6,618 existing rows from 2.1.4. Assigned functional labels to 2,140 rows and moved the remaining 4,478 to Utilities and Tools / Unclassified. The release also corrects 202 existing functional mappings. It revises 7 repaired names. |
| 2.2.1 | — | Assigned functional labels to 1,192 of the 4,478 unresolved rows and corrected 3 of the 1,210 existing labels reviewed. App identities, names and the taxonomy are unchanged. |
| 2.2.2 | — | Assigned functional labels to 27 of the 3,286 unresolved rows across 26 package keys. The dictionary retains all 28,088 entries and the same taxonomy. |
| 2.2.3 | — | Assigned functional labels to 42 entries across 40 package keys and corrected 36 existing labels. All names, package keys and taxonomy definitions are unchanged. |
| 2.2.4 | — | Assigned functional labels to 87 previously unresolved entries across 49 package keys. The taxonomy and all app identifiers are unchanged. |
| 2.2.5 | — | Assigned functional labels to 61 previously unresolved entries across 30 package keys. Names, package keys and taxonomy definitions are unchanged. |
| 2.2.6 | — | Assigned functional labels to 78 previously unresolved entries across 70 package keys. App names, package keys and taxonomy definitions are unchanged. |
| 2.2.7 | — | Assigned functional labels to 45 previously unresolved entries across 35 package keys. Names, package keys and taxonomy definitions are unchanged. |
| 2.2.8 | — | Assigned functional labels to 313 previously unresolved entries across 313 package keys. Names, package keys and taxonomy definitions are unchanged. |
| 2.2.9 | — | Assigned functional labels to 166 previously unresolved entries across 166 package keys. Names, package keys and taxonomy definitions are unchanged. |

The maintainer designated 2.2.0 as a review milestone. This one-time
exception changes the parent of `Unclassified` without adding app identities.
It preserves all 14 functional L1 categories and 31 functional L2 categories.
In 2.2.9, the identity or function of 2,467 entries across 2,396 package keys
remains unresolved. Exclude `Unclassified` when counting identified tool use.
A dictionary match to this pair differs from a failed match and from
the `Others / Unclassified` fallback in the default category policy.

The v261019 release was first recorded as `v2.0.0` and later as `2.0.0`. Legacy date identifiers remain as aliases in
provenance and historical filenames. Relabeling v261019 as 2.0.0 changes only
the version metadata; its values, types, order, column names, and missingness
are identical. `v261012` remains a historical pre-v1.0.0 snapshot without a
retroactively assigned semantic version.

## Packaging and provenance

The public dataset remains a five-character-column data frame:
`App_Name`, `App_Name_Repaired`, `App_UUID`, `Level_1_Category`, and
`Level_2_Category`. Store version, source, and license information in
`dictionary_provenance` rather than in repeated columns. Confidence ratings,
evidence URLs, review IDs, and usage statistics remain outside the public
dictionary, and GPL-3 attribution is recorded in `COPYRIGHTS`.

`DESCRIPTION` versions the software, `dictionary_version` versions the
dictionary, and scientific schema versions describe output structure and
semantics. A dictionary-only change does not force a software or
scientific-schema bump, though a later published package archive containing
updated data still requires a distinct package release number and standard
release approval. Always record the dictionary version and content hash in
category provenance, as version text alone never proves artifact equivalence.
Existing caches and DataBox releases retain their recorded dictionary until an
explicitly authorized category update is run. Residual labels are provisional
and do not demonstrate low usage, a functional category, or completed
independent review.

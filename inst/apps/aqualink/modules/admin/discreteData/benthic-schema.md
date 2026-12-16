# Benthic import and AquaCache patch 76

The [workbook contract](../../../www/benthic/guide.html) covers routine analyses with at least one raw observation and one counted portion per workbook sample. The patch 76 tables support this workflow without a migration. See AquaCache `inst/patches/patch_76/benthic.sql`, `benthic_review.sql` and `benthic_import.sql`.

| Data | Storage and constraints |
|---|---|
| Sample assignment | `discrete.samples` holds collection details. Linking leaves them intact. Distinct workbook labels create distinct analyses even if assigned to the same stored sample. |
| Laboratory metadata | `discrete.benthic_analyses` stores the reported label and date, lab sample and report numbers, taxonomist, release status and source key. The reported date can differ from the stored sample date. |
| Processing | The insert trigger creates portion 1 in `discrete.benthic_count_portions`. The importer records the fraction and laboratory sieve size when supplied. An unknown fraction stays null. |
| Direct observations | `discrete.benthic_taxon_counts` retains nonnegative integers, stage, flag, original name and laboratory code (falling back to submitted TSN when no code is given). Rank helps matching. The submitted TSN and original rank are available in the workbook, with the linked rank coming from the catalogue. |
| Published results | `discrete.benthic_reported_counts` stores a numeric count and separate resolution, inclusion and subtotal fields. The writer checks the number of rows inserted through the resolution lookup. A subtotal cannot have a taxon link. |
| Audit trail | The standard workbook remains the source document in `discrete.import_runs`. Its coordinates identify imported cells. The configuration snapshot records supporting document names, hashes and IDs. Each sample links to all files through `discrete.sample_documents`. |

## Boundaries for review

- The schema can store field effort, multiple portions, QC analyses and superseding revisions. This importer does not create those relationships. Flattening independent portions loses their denominators. Resaving a revised file as a new routine analysis can double count a sample because the duplicate check is document-based.
- `discrete.benthic_taxon_totals` rolls linked observations up the hierarchy by portion for current released routine analyses. It includes flagged observations and excludes unlinked names. Report inclusion flags apply to the reported series only. Reconcile each resolution independently.
- Reported counts carry no general unit field. Density, biomass, percentages and biotic indices need separate typed storage. Confirm requirements before extending the schema.
- Draft visibility applies to analyses. All documents follow sample sharing, including previously stored documents reused by hash. Split files by intended audience before upload. The transaction locks documents before samples and recalculates sharing for all document IDs before completion.
- Deployment needs patch 76 including the ITIS reference, reporting resolutions and active `benthic_workbook` source, plus an AquaCache package with benthic lookup and write functions. The patch 75 schema lacks these tables.

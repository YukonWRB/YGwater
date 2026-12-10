# Discrete import preprocessors

Add one R file per format in this directory. Give it a lowercase filename such as `esdat_2e.R`. AquaLink discovers these files in the installed package and lists their labels in **Manage import setups**.

End the file with a named list containing the adapter's stable `id`, display `label`, `version`, accepted `extensions` (including dots), and `read` function. Set `instructions` to a character vector with one short paragraph per entry. Include the file format, the required files or archive members, and any limits on what the preview includes. AquaLink displays this text in the format builder and next to the selected format on **Add discrete data**. A `column_map` can suggest mappings from output headings and list extra columns used to match source parameters.

`read(path)` receives the original upload and returns a list with `rows`, a table with one row per result, and `source_row_number`, a vector of original record numbers in the same order. It may also return `omitted`, a named integer vector of excluded result counts for the preview. Raise an error if the file cannot be read or required joins are ambiguous. Preserve lab identifiers and source values for mapping and keep parsers independent of the database and Shiny session.

For sample worksheets, optional `worksheet` and `omitted_samples` fields identify the tab read and count skipped samples by reason. A descriptor can identify a `sample_type_column` containing AquaCache sample type names and a `media_by_location_suffix` map from location type suffixes to media names. The preview resolves these names using the destination catalogue. Set `require_sample_time = TRUE` when a blank clock should leave the collection datetime unresolved.

The format saves the adapter ID in its parser settings. Keep published IDs stable and increment the adapter version when its output changes. The import run records that version and uses the original upload as its source document.

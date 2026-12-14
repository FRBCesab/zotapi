# Retrieve Zotero Collections

Retrieves all collections accessible through the Zotero API from either
a user library or a group library, including nested subcollections.

## Usage

``` r
zapi_get_collections(library_id, scope, api_key = NULL)
```

## Arguments

- library_id:

  a character string or a numeric value. The Zotero user or group
  library identifier.

- scope:

  a character string specifying the library type. Supported values are
  `"user"` and `"group"`.

- api_key:

  (optional) a character string. The Zotero API key. If `NULL`, the key
  is retrieved from the `ZOTERO_API_KEY` environment variable. Users can
  configure this variable in their `.Renviron` file.

## Value

A data.frame containing four columns:

- `collection_name`: Collection name.

- `collection_key`: Zotero collection identifier.

- `parent_collection_key`: Parent collection identifier, or `NA` for
  top-level collections.

- `collection_path`: Full hierarchical collection path.

If no collections are found, an empty data.frame with the corresponding
columns is returned.

## Details

Each collection is returned with its identifier, name, parent collection
identifier and full hierarchical path.

Collection paths use `/` as a separator without surrounding spaces.

## Examples

``` r
if (FALSE) { # \dontrun{
# Replace library_id with your Zotero user ID.
zapi_get_collections(library_id = "<LIBRARY_ID>")
} # }
```

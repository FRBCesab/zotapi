# Retrieve Zotero Collection Items

Retrieves all bibliographic items belonging to a specific collection
from a Zotero user or group library through the Zotero Web API.

## Usage

``` r
zapi_get_collection_items(library_id, scope, collection_key, api_key = NULL)
```

## Arguments

- library_id:

  a character string or numeric value. The Zotero user or group library
  identifier.

- scope:

  a character string specifying the library type. Supported values are
  `"user"` and `"group"`.

- collection_key:

  a character string. The Zotero collection identifier.

- api_key:

  (optional) a character string. The Zotero API key. If `NULL`, the key
  is retrieved from the `ZOTERO_API_KEY` environment variable. Users can
  configure this variable in their `.Renviron` file.

## Value

A data.frame containing bibliographic metadata, creators, tags and
collection information.

If no bibliographic items are found, an empty data.frame with the
corresponding columns is returned.

## Details

Items include their bibliographic metadata, creators, tags and
associated collection information.

Notes and attachments are excluded.

Items belonging to multiple collections are returned once for each
collection assignment.

## Examples

``` r
if (FALSE) { # \dontrun{
zapi_get_collection_items(
  library_id = "<LIBRARY_ID>",
  scope = "user",
  collection_key = "<COLLECTION_KEY>"
)
} # }
```

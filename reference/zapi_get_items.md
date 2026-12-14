# Retrieve Zotero Bibliographic Items

Retrieves all bibliographic items from either a Zotero user library or a
group library through the Zotero Web API.

## Usage

``` r
zapi_get_items(library_id, scope, api_key = NULL)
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

A data.frame containing bibliographic metadata, creators, tags and
collection information.

If no bibliographic items are found, an empty data.frame with the
corresponding columns is returned.

## Details

Items include their bibliographic metadata, creators, tags and
associated collection information.

Notes and attachments are excluded.

Items belonging to multiple collections are returned once for each
collection assignment. Items without a collection assignment are also
included.

## Examples

``` r
if (FALSE) { # \dontrun{
# Replace library_id with your Zotero user ID.
zapi_get_items(library_id = "<LIBRARY_ID>", scope = "user")
} # }
```

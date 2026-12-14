# Retrieve a Zotero Bibliographic Item

Retrieves a single bibliographic item from a Zotero user or group
library through the Zotero Web API.

## Usage

``` r
zapi_get_item(library_id, scope, item_key, api_key = NULL)
```

## Arguments

- library_id:

  a character string or numeric value. The Zotero user or group library
  identifier.

- scope:

  a character string specifying the library type. Supported values are
  `"user"` and `"group"`.

- item_key:

  a character string. The Zotero item identifier.

- api_key:

  (optional) a character string. The Zotero API key. If `NULL`, the key
  is retrieved from the `ZOTERO_API_KEY` environment variable.

## Value

A data.frame containing bibliographic metadata, creators, tags and
collection information.

## Details

The returned item includes bibliographic metadata, creators, tags and
associated collection information.

Notes and attachments are excluded.

Items belonging to multiple collections are returned once for each
collection assignment. Items without a collection assignment are also
included.

## Examples

``` r
if (FALSE) { # \dontrun{
zapi_get_item(
  library_id = "<LIBRARY_ID>",
  scope = "user",
  item_key = "<ITEM_KEY>"
)
} # }
```

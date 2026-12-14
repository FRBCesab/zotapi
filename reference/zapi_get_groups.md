# Retrieve Zotero Groups

Retrieves the groups accessible to a Zotero user through the API. By
default, returns group identifiers and names. Detailed group information
can optionally be retrieved.

## Usage

``` r
zapi_get_groups(user_id, detailed = FALSE, api_key = NULL)
```

## Arguments

- user_id:

  a character string or a numeric The Zotero user identifier (numeric
  ID, not username).

- detailed:

  a logical. If `TRUE`, returns detailed information about each group.
  If `FALSE` (default), returns only group identifiers and names.

- api_key:

  (optional) a character string. The Zotero API key. If `NULL`, the key
  is retrieved from the `ZOTERO_API_KEY` environment variable. Users can
  configure this variable in their `.Renviron` file.

## Value

A data.frame containing information about the groups accessible to the
user.

If `detailed = FALSE`, the data.frame contains two columns:

- `group_name`: Group library name

- `group_id`: Zotero group library identifier (character string)

If `detailed = TRUE`, the data.frame contains nine columns:

- `group_name`: Group library name

- `group_id`: Zotero group library identifier (character string)

- `zotero_url`: URL of the group's Zotero webpage

- `last_modified`: Date and time of the group's last modification

- `num_items`: Number of items in the group's library

- `group_type`: Group type (e.g. PublicClosed)

- `library_editing`: Group library editing permissions

- `library_reading`: Group library reading permissions

If no groups are found, an empty data.frame with the corresponding
columns is returned.

## Examples

``` r
if (FALSE) { # \dontrun{
# Replace <USER_ID> with your Zotero user ID.
zapi_get_groups(user_id = "<USER_ID>")
} # }
```

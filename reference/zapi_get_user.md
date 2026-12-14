# Retrieve Zotero User Information

Retrieves information about the Zotero user associated with an API key,
including the user identifier and username.

## Usage

``` r
zapi_get_user(api_key = NULL)
```

## Arguments

- api_key:

  (optional) a character string. The Zotero API key. If `NULL`, the key
  is retrieved from the `ZOTERO_API_KEY` environment variable. Users can
  configure this variable in their `.Renviron` file.

## Value

A data.frame with the follwing two columns:

- `user_id`: Zotero user identifier (character string)

- `username`: Zotero username.

## Examples

``` r
if (FALSE) { # \dontrun{
user <- zapi_get_user()
user$user_id
user$username
} # }
```

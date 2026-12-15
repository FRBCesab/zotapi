# zotapi <img src="man/figures/logo.png" align="right" style="float:right; height:120px;"/>

<!-- badges: start -->

![Lifecycle Maturing](https://img.shields.io/badge/Lifecycle-Maturing-007EC6)
[![R CMD Check](https://github.com/frbcesab/zotapi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/frbcesab/zotapi/actions/workflows/R-CMD-check.yaml)
[![Website](https://github.com/frbcesab/zotapi/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/frbcesab/zotapi/actions/workflows/pkgdown.yaml)
[![codecov](https://codecov.io/gh/frbcesab/zotapi/graph/badge.svg?token=pTqQ0978iE)](https://codecov.io/gh/frbcesab/zotapi)
[![License: GPL (>= 2)](https://img.shields.io/badge/License-GPL%20%28%3E%3D%202%29-blue.svg)](https://choosealicense.com/licenses/gpl-2.0/)

<!-- badges: end -->

## Overview

The goal of the R package `zotapi` is to provide a convenient R interface to
retrieve bibliographic references and associated metadata from Zotero libraries
through the [Zotero Web API v3](https://www.zotero.org/support/dev/web_api/v3/).

The package interacts with Zotero through read-only API requests (GET only).
It never modifies Zotero libraries or their contents.

Beyond data retrieval, `zotapi` aims to facilitate the preparation and
manipulation of bibliographic datasets before conducting bibliometric analyses.

The package follows two main objectives:

1. **Retrieve bibliographic data from Zotero**. Access public and private user
   and group libraries, retrieve bibliographic references, and collect
   associated metadata, including tags and collection information.
2. **Prepare bibliographic data for subsequent analyses**. Provide a collection
   of convenient functions to normalize, filter, select and summarize
   bibliographic datasets locally in R.

Only bibliographic items are retrieved; notes and attachments are automatically
excluded.

## Features

### Retrieve bibliographic data from Zotero

`zotapi` provides functions to retrieve information directly from Zotero
libraries.

Available functions include:

- [`zapi_get_user()`](https://frbcesab.github.io/zotapi/reference/zapi_get_user.html):
  retrieve the user identifier and username associated with an API key
- [`zapi_get_groups()`](https://frbcesab.github.io/zotapi/reference/zapi_get_groups.html):
  retrieve Zotero group libraries in which the user is an administrator or
  member, along with their associated information
- [`zapi_get_collections()`](https://frbcesab.github.io/zotapi/reference/zapi_get_collections.html):
  retrieve collections, including nested subcollections and their hierarchical
  paths
- [`zapi_get_items()`](https://frbcesab.github.io/zotapi/reference/zapi_get_items.html):
  retrieve bibliographic items from a user or group library
- [`zapi_get_collection_items()`](https://frbcesab.github.io/zotapi/reference/zapi_get_collection_items.html):
  retrieve bibliographic items belonging to a specific collection
- [`zapi_get_item()`](https://frbcesab.github.io/zotapi/reference/zapi_get_item.html):
  retrieve a specific bibliographic item using its Zotero item key

Bibliographic items are returned as a `data.frame` with a consistent set of
columns across item types, including:

- Bibliographic metadata (title, date, author, DOI, journal, book author,
  publisher, etc.).
- Tags associated with each item.
- Collection identifiers, names and hierarchical paths.

Some additional features include:

- Automatic pagination to retrieve all available results.
- Support for both user and group libraries.
- Support for public libraries (no authentication required) and private
  libraries (API key required).
- Preservation of collection identifiers and hierarchical information.
- Handling of items assigned to multiple collections.

### Prepare bibliographic data

> [!NOTE]
> Bibliographic data preparation functions are currently under development.

Once bibliographic references have been retrieved, `zotapi` aims to provide
convenient functions to prepare bibliographic datasets locally.

This includes operations such as:

- Normalizing fields (publication years, author names, journal names, etc.)
- Filtering and selecting bibliographic references.
- Identifying duplicate references.
- Counting and summarizing bibliographic information.

These functions are intended to operate directly on the `data.frame` objects
returned by the `zapi_get_item()` and `zapi_get_*_items()` functions.

Data manipulation functions operate locally, without additional API requests,
and are designed to be pipe-friendly.

## Installation

The development version of `zotapi` can be installed from GitHub:

```r
## Install 'pak' if necessary
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak")
}

## Install 'zotapi' from GitHub
pak::pak("frbcesab/zotapi")
```

## Authentication

Most `zotapi` functions do not require an API key to access public Zotero
libraries.

However, an API key is required in two situations:

- Accessing private Zotero libraries.
- Using [`zapi_get_user()`](https://frbcesab.github.io/zotapi/reference/zapi_get_user.html),
  which retrieves the user identifier and Zotero username associated with an
  API key.

### Create a Zotero API key

To create an API key:

1. Log in to your Zotero account.
2. Navigate to Settings → Security → Applications.
3. Select **Create new private key**.
4. Choose a name (e.g. `zotapi`).
5. Configure the permissions as follows<sup>1</sup>:

- _Personal Library_: Allow library access
- _Default Group Permissions_: Read Only

6. Store your API key securely (see below).

<sup>1</sup> Since `zotapi` only performs read-only GET requests, read access
is sufficient. Write permissions are not required.

### Store your API key

You can store your API key in the **ZOTERO_API_KEY** environment variable in
your `.Renviron` file.

Run [`usethis::edit_r_environ()`](https://usethis.r-lib.org/reference/edit.html)
to open this file, and add the following line:

```
ZOTERO_API_KEY='your_api_key'
```

After saving the file, restart your R session.

`zotapi` will automatically retrieve the API key whenever a function requires
authentication and `api_key = NULL`.

Alternatively, you can provide the API key directly through the `api_key`
argument of a function.

## Get started

### Retrieve bibliographic items

To retrieve all bibliographic items from a Zotero user or group library:

```r
items <- zotapi::zapi_get_items(
  library_id = "<GROUP_LIBRARY_ID>",
  scope = "group"
)
```

To retrieve items from a specific collection:

```r
items <- zotapi::zapi_get_collection_items(
  library_id = "<GROUP_LIBRARY_ID>",
  scope = "group",
  collection_key = "<COLLECTION_KEY>"
)
```

Both functions return a `data.frame` containing bibliographic metadata,
creators, tags and collection information, ready for further manipulation.

### Prepare bibliographic data

> [!NOTE]
> Bibliographic data preparation functions are currently under development.

## Documentation

> [!NOTE]
> Package vignettes providing further documentation and practical examples are
> planned.

## Contributing

All types of contributions are encouraged and valued. For more information,
check out our [Contributor Guidelines](https://github.com/frbcesab/zotapi/blob/main/CONTRIBUTING.md).

Please note that the `zotapi` project is released with a
[Contributor Code of Conduct](https://www.contributor-covenant.org/version/3/0/code_of_conduct/).
By contributing to this project, you agree to abide by its terms.

## Citation

If you use `zotapi` in your research, please cite the package as follow:

> Casajus N (2026) zotapi: Retrieve and Prepare Bibliographic Data from Zotero
> Libraries. R package version 0.0.0.9000,
> <https://github.com/frbcesab/zotapi/>.

You can also run:

```r
citation("zotapi")
```

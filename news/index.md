# Changelog

## plyxp 1.7.10

- [`vec_group_loc()`](https://jtlandis.github.io/plyxp/reference/vec_group_id.md)
  performance for DFrame objects has improved.
- summarize should now work with CompressedList objects.

## plyxp 1.7.9

- [`vec_group_id()`](https://jtlandis.github.io/plyxp/reference/vec_group_id.md)
  and
  [`vec_group_loc()`](https://jtlandis.github.io/plyxp/reference/vec_group_id.md)
  now have specialized methods for S4 “CompressedList” virtual classes.
- The IRanges packed is now imported because SummarizedExperiment
  already imports this package.

## plyxp 1.7.8

- summarizing with a DFrame result should work as expected
- New “Slicing” section in the vignette demonstrating the `slice_*()`
  functions on the airway dataset. Vignette section headings were
  standardized to sentence case, and the
  [`group_by()`](https://jtlandis.github.io/plyxp/reference/group_by.md)
  section was renamed “Grouping”.

## plyxp 1.7.7

- various `slice_*()` functions are now supported.

  - [`slice_min()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)/`slice_max` -
    slice the
    [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    or
    [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    contexts.

  - NOTE: due to how these functions are called, either the
    [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    or the
    [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    context can be used independently. They may only be used together if
    either `n` or `prop` args are named. In other words the following
    does not work:

    \
    [`slice_min`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``bar``)``)`

    but the following does:

    \
    `xp`` ``|>`\
    `  `[`slice_min`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(`[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``bar``)``, n ``=`` ``1``)`\
    \
    `# or the following`\
    `xp`` ``|>`\
    `  `[`slice_min`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(`[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``)`` ``|>`\
    `  `[`slice_min`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(`[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``bar``)``)`

  - [`slice_head()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)/[`slice_tail()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md) -
    slice the head or tail of a context.

  - NOTE: for a data.frame, these S3 generics do not use the `...`
    argument. For `PlySummarizedExperiment` objects, the `...` is used
    to specify the
    [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    or
    [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
    contexts, and requires these expressions to be empty. You must also
    explicitly name the `n` or `prop` argument.

    \
    [`slice_head`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, n ``=`` ``1``)`\
    [`slice_tail`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, n ``=`` ``1``)`\
    [`slice_head`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, n ``=`` ``2``)`

- [`slice_sample()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md) -
  sample rows and/or columns.

- NOTE: similar to
  [`slice_head()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)/[`slice_tail()`](https://jtlandis.github.io/plyxp/reference/slice_extras.md),
  empty context calls can be used to indicate which contexts to sample.
  Additionally, if they are not empty, then the value is implied to be
  the `weight_by` argument for that context.

  \
  `# uniform sample of both`\
  [`slice_sample`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, n ``=`` ``2``)`\
  `` # sample by weighting rows by `foo`, and cols by `bar` ``\
  [`slice_sample`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``bar``)``, n ``=`` ``2``)`\
  `` # sample by weighting rows by `foo`, and uniform cols ``\
  [`slice_sample`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``, n ``=`` ``2``)`\
  `` # sample by weighting rows by `foo` ``\
  [`slice_sample`](https://jtlandis.github.io/plyxp/reference/slice_extras.md)`(``xp``, weight_by ``=`` `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``foo``)``, n ``=`` ``2``)`

## plyxp 1.7.6

- `group_by.PlySummarizedExperiment` now accepts S4Vector objects. As a
  result, `plyxp_groups`, the structure returned by
  `group_data.PlySummarizedExperiment` holds
  [`S4Vectors::DataFrame`](https://rdrr.io/pkg/S4Vectors/man/DataFrame-class.html)
  objects instead of tibbles.

## plyxp 1.7.5

- [`across()`](https://dplyr.tidyverse.org/reference/across.html)
  switches to proper context if user specifies a context function.

- [`ungroup()`](https://jtlandis.github.io/plyxp/reference/group_data.md)
  can now drop entire
  [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  or
  [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  contexts, without touching the other:

  \
  `gse`` ``<-`` `[`group_by`](https://jtlandis.github.io/plyxp/reference/group_by.md)`(``se_simple``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``direction``, ``length``)``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``condition``)``)`\
  [`ungroup`](https://jtlandis.github.io/plyxp/reference/group_data.md)`(``gse``)`\
  [`ungroup`](https://jtlandis.github.io/plyxp/reference/group_data.md)`(``gse``, `[`cols`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``)`\
  [`ungroup`](https://jtlandis.github.io/plyxp/reference/group_data.md)`(``gse``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``)``)`\
  [`ungroup`](https://jtlandis.github.io/plyxp/reference/group_data.md)`(``gse``, `[`rows`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)`(``length``)``)`

- [`group_by()`](https://jtlandis.github.io/plyxp/reference/group_by.md)
  allows .features and .samples in the rows and cols contexts
  respectively.

- [`group_by()`](https://jtlandis.github.io/plyxp/reference/group_by.md)
  .add parameter now works as expected

- A minor memory leak was discovered due to an unexpected interaction of
  inlining data into function bodies and the R JIT compiler. This has
  now been fixed within the offending internal function: `add_bind()`

- now supports DataFrames as columns within the
  [`rowData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  and
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  of a `SummarizedExperiment` object.

- plyxp is less strict about the return type in the assays context. If
  the object has the correct dimensions no coersion occurs. If the
  object is 1D scalar, it creates a simple matrix replicated with that
  value. Otherwise the size is checked to either be equal to the
  expected 2D (matrix), or a multiple of it (array).

## plyxp 1.7.4

- `method(vec_slice, class_DF)` now properly slices the rownames instead
  of the elementMetadata
- Added Preprint to README
- fixed show_tidy bug with “vec_restore.vec_phantom”, now using internal
  `vec_slice` to extract rows
- Addining a `vec_size` variant for support of vec_phantom

## plyxp 1.7.2

- `mutate.PlySummarizedExperiment` can now remove assays with `NULL` in
  the assays context.

## plyxp 1.6.1

- Corrected regression of 1.4.2

## plyxp 1.5.5

- [`plyxp::vec_ptype_common`](https://jtlandis.github.io/plyxp/reference/vec_ptype_common.md)
  should now be aware of the vctrs_partial class.

## plyxp 1.5.1

### Breaking Changes

- location of group data is no longer stored on the metadata of the
  `SummarizedExperiment` but instead split between the metadata of the
  [`rowData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  and
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  respectively for row and column groupings. This is in preparation of
  biocmask integration.

## plyxp 1.4.2

- fixed bug when summarizing a plyxp object by the rows and not columns
  would result in assays not being constructed in the correct order.

## plyxp 1.4.1

- fixed bug with recusion case of
  `plyxp::list_unchop(list(NULL), ptype = NULL)`

## plyxp 1.4.0

- Biocondcutor 3.22 release

## plyxp 1.3.11

- `summarize.PlySummarizedExperiment` now allows no assay context
  arguments.
- dynamic dots are now permitted within context functions. Namely doing
  something like `rows("{foo}" := bar)` where `foo` is some character
  string, will now work properly
- allow scalar values in
  [`arrange()`](https://jtlandis.github.io/plyxp/reference/arrange.md)
  and ungrouped instances.
- `plyxp` now exports
  [`dplyr::group_split`](https://dplyr.tidyverse.org/reference/group_split.html)
  and a method for `PlySummarizedExperiment` objects
- `slice.PlySummarizedExperiment` will now remove indices that are
  outside of each group - more inline with how
  [`dplyr::slice()`](https://dplyr.tidyverse.org/reference/slice.html)
  works.

## plyxp 1.3.5

- Corrected issue where using `group_by(xp, rows(foo = some_scalar))`
  would not create proper groupings
- Corrected issue where scalars would capture an empty evaluation
  environment, which would cause any context specific transforms to
  fail. This was corrected by checking if the quo also has a
  transformation set, and if so, changes the environment (if empty) to
  the calling env.

## plyxp 1.3.2

- [`slice()`](https://jtlandis.github.io/plyxp/reference/slice.md) has
  been added as a supported function for `PlySummarizedExperiment`
  objects.
- Various methods that were not yet implement for
  `PlySummarizedExperiment` are now available:
  - metadata/`metadata<-`
  - rownames/`rownames<-`
  - colnames/`colnames<-`
  - dimnames/`dimnames<-`
  - nrow/ncol
- Corrected issue in which across was not working in the default
  `assays` context.
- can now use
  [`cols()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md),
  [`rows()`](https://jtlandis.github.io/plyxp/reference/plyxp-context.md)
  or
  [`assays()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  as the first argument of
  [`across()`](https://dplyr.tidyverse.org/reference/across.html) to
  specify which cols from potentially different contexts to pull data
  from.

## plyxp 1.2.7

- [`ungroup()`](https://jtlandis.github.io/plyxp/reference/group_data.md)
  now properly ungroups the named rows() or cols() columns.
- [`ungroup()`](https://jtlandis.github.io/plyxp/reference/group_data.md)
  now does not drop groupings in other contexts if they exists.

## plyxp 1.2.5

- [`pull.PlySummarizedExperiment()`](https://jtlandis.github.io/plyxp/reference/pull.md)
  now uses
  [`tidyselect::vars_pull()`](https://tidyselect.r-lib.org/reference/vars_pull.html)
  under the hood, which should have more consistent behavior to the
  original.

## plyxp 1.2.4

- dplyr functions on plyxp objects now allow for empty arguments, which
  will be ignored.
- [`pull.PlySummarizedExperiment()`](https://jtlandis.github.io/plyxp/reference/pull.md)
  now allows for pulling the names of the rowData or colData by
  specifying `rows(.features)` and `cols(.samples)` respectively.

## plyxp 1.2.0

- Bioconductor 3.21 release

## plyxp 1.1.1

- added
  [`plyxp_on()`](https://jtlandis.github.io/plyxp/reference/plyxp.md) as
  a way to have further interior mutability on the SummarizedExperiment
  class.

## plyxp 1.0.0

- BioConductor 3.20 release

## plyxp 0.99.24

- Since `plyxp` does not have a conflict with `tidySummarizedExperiment`
  anymore, we have removed package startup messages warning of potential
  conflicts.

## plyxp 0.99.21

- Fixed documentation of
  [`?plyxp::mutate`](https://jtlandis.github.io/plyxp/reference/mutate.md)
  and other dplyr functions reexported by `plyxp`.
- `PlySummarizedExperiment` should be able to hold any
  `SummarizedExperiment` object

## plyxp 0.99.20

- plyxp now wraps `SummarizedExperiment` in a shell class named
  `PlySummarizedExperiment` to avoid conflicts with
  `tidySummarizedExperiment`.
  - Use
    [`PlySummarizedExperiment()`](https://jtlandis.github.io/plyxp/reference/new_plyxp.md)
    or
    [`new_plyxp()`](https://jtlandis.github.io/plyxp/reference/new_plyxp.md)
    to create a new object.
  - Use standard Generics
    [`se()`](https://jtlandis.github.io/plyxp/reference/PlySummarizedExperiment-methods.md)
    and `se<-()` to get and set the underlying `SummarizedExperiment`
    object.
  - plyxp `dplyr` verbs are now defined for `PlySummarizedExperiment`
    objects instead of `SummarizedExperiment` objects.
  - `PlySummarizedExperiment` uses enhanced printing methods to display
    `SummarizedExperiment` objects in a tidy format.

## plyxp 0.99.19

- Package renamed to `plyxp` to be more specific about its functionality

## plyxp 0.99.18

- messages checking for conflicts use `cli::` methods for pretty
  printing
- Vignette typo correction

## plyxp 0.99.13

- `print.SummarizedExperiment` has been renamed to
  `show_tidy.SummarizedExperiment` and `show_tidy` is exported as an S3
  generic.
- Adjust show function display original show method by default. using
  [`show_tidy()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md)
  is now opt-in via options or
  [`use_show_tidy()`](https://jtlandis.github.io/plyxp/reference/plyxp-printing.md).
- Verbose messages checking if `tidySummarizedExperiment` is already
  attached or ever becomes loaded with `plyxp`.
- change README and Vignette explaining this package provides an
  alternative approach to `tidySummarizedExperiment` to manipulating
  `SummarizedExperiment` objects. For now they are exclusive in their
  functionality, but there may be plans to reconsile conflicts in the
  future!

## plyxp 0.99.12

- developer subscribed to bioc-devel mailing list
- used `<-` assignment instead of `=` in top-level functions

## plyxp 0.99.11

Biocondcutor Submission version!

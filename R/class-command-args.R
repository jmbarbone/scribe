#' {scribe} command arguments
#'
#' Reference class object for managing command line arguments.
#'
#' @details This class manages the command line argument inputs when passed via
#'   the [Rscript] utility.  Take the simple script below which adds two
#'   numbers, which we will save in an executable file called `add.R`,
#'
#'   ```sh
#'   #!/usr/bin/env Rscript
#'
#'   library(scribe)
#'   ca <- command_args()
#'   ca$add_argument("--value1", default = 0L)
#'   ca$add_argument("--value2", default = 0L)
#'   args <- ca$parse()
#'   writeLines(args$value1 + args$value2)
#'   ```
#'
#'   When called by a terminal, we can pass arguments and return a function.
#'
#'   ```sh
#'   add.R --value1 10 --value2 1
#'   11
#'   ```
#'
#'   When testing, you can simulate command line arguments by passing them into
#'   the `input` field. By default, this will grab values from
#'   [base::commandArgs()], so use with the [Rscript] utility doesn't require
#'   any extra steps.
#'
#'   Most methods are designed to return `.self`, or the [scribeCommandArgs]
#'   class. The exceptions to these are the `$get_*()` methods, which return
#'   their corresponding values, and `$parse()` which returns a named `list` of
#'   the parsed input values.
#'
#'   Calling `$parse()` runs argument resolution and execution in two distinct
#'   phases:
#'
#'   ```
#'   ca$parse()
#'     |-- 1. ca$resolve()
#'     |     |-- super args (---help, ---version)
#'     |     |-- stop = "hard", then stop = "soft"
#'     |     |-- flags and lists, then positional and "..." (dots)
#'     |     '-- sets arg$value, arg$resolved = TRUE, ca$values, ca$resolved
#'     |-- 2. arg$execute() for each arg (super args, then included/added args)
#'     |     '-- 0 params: execute() | 1: execute(arg) | 2+: execute(arg, ca)
#'     '-- 3. clean names and return named list of resolved values
#'   ```
#'
#'   Because `arg$execute()` runs after `$resolve()` completes, calling
#'   `$resolve()` alone resolves values without triggering `execute`, and every
#'   `execute` function can read any resolved value from `ca$get_values()`.
#'
#' @field input `[character]`\cr A character vector of command line arguments.
#'   See also [command_args()]
#' @field values `[list]`\cr A named `list` of values.  Empty on initialization
#'   and populated during argument resolving.
#' @field args `[list]`\cr A List of [scribeArg]s
#' @field description `[character]`\cr Additional help information
#' @field included `[character]`\cr Default [scribeArg]s to include
#' @field examples `[character]`\cr Examples to print with help
#' @field comments `[character]`\cr Comments printed with
#' @field resolved `[logical]`\cr A `logical` value indicated if the
#'   `$resolve()` method has been successfully executed.
#' @field working `[character]`\cr A copy of `input`.  Note: this is used to
#'   track parsing progress and is not meant to be accessed directly.
#' @field stop `[character]`\cr Determines parsing
#' @field supers `[list]`\cr A list of `scribeSuperArgs`s
#'
#' @examples
#' # command_args() is recommended over direct use of scribeCommandArgs$new()
#'
#' ca <- scribeCommandArgs(c(1, 2, 3, "--verbose"))
#' ca$add_argument("--verbose", action = "flag")
#' ca$add_argument("...", "values", info = "values to add", default = 0.0)
#' args <- ca$parse()
#'
#' if (args$verbose) {
#'   message("Adding ", length(args$values), " values")
#' }
#'
#' sum(args$values)
#'
#' # $parse() returns a named list, which means scribeCommandArgs can function
#' # as a wrapper for calling R functions inside Rscript
#'
#' ca <- scribeCommandArgs(c("mean", "--size", 20, "--absolute"))
#' ca$add_argument("fun", action = "list")
#' ca$add_argument("--size", default = 5L)
#' ca$add_argument("--absolute", action = "flag")
#' args <- ca$parse()
#'
#' my_function <- function(fun, size, absolute = FALSE) {
#'   fun <- match.fun(fun)
#'   x <- sample(size, size, replace = TRUE)
#'   res <- fun(x)
#'   if (absolute) res <- abs(res)
#'   res
#' }
#'
#' do.call(my_function, args)
#'
#' # `execute` functions run during $parse() after $resolve() completes,
#' # so an earlier argument can inspect values resolved from later arguments
#' ca <- scribeCommandArgs(c("--count", "3"))
#' ca$add_argument(
#'   "--notify",
#'   action = "flag",
#'   default = TRUE,
#'   execute = function(self, ca) {
#'     if (isTRUE(self$get_value())) {
#'       message("count is ", ca$get_values()[["count"]])
#'     }
#'   }
#' )
#' ca$add_argument("--count", default = 1L)
#'
#' ca$resolve() # resolves values only; does not run execute
#' ca$parse()   # runs execute after resolution and returns values
#' @family scribe
#' @export scribeCommandArgs
#' @exportClass scribeCommandArgs
# nolint next: object_name_linter.
scribeCommandArgs <- methods::setRefClass(
  "scribeCommandArgs",
  fields = list(
    input = "character",
    values = "list",
    args = "list",
    description = "character",
    included = "character",
    examples = "character",
    comments = "character",
    resolved = "logical",
    working = "character",
    stop = "character",
    supers = "list"
  )
)

scribeCommandArgs$methods(
  # creates the object
  initialize = function(
    input = "",
    include = c("help", "version", NA_character_),
    supers = include
  ) {
    "Initialize the \\link{scribeCommandArgs} object.  The wrapper
    \\code{\\link[=command_args]{command_args()}} is recommended rather than
    calling this method directly.

    \\describe{
      \\item{\\code{input}}{A \\code{character} vector of command line arguments
        to parse}
      \\item{\\code{include}}{A character vector denoting which default
        \\link{scribeArg}s to include in \\code{args}}
      \\item{\\code{supers}}{A character vector denoting which default
        \\code{scribeSuperArg}s to include in \\code{supers} (i.e., arguments
        called with `---` prefixes)}
    }"
    ca_initialize(.self, input = input, include = include, supers = supers)
  },

  show = function(...) {
    "Print the \\link{scribeCommandArgs} object"
    ca_show(.self, ...)
  },

  version = function() {
    "Print the \\link{scribe-package} version"
    print_scribe_version()
  },

  help = function() {
    "Print the help information"
    ca_help(.self)
  },

  resolve = function() {
    "Resolve the values of each \\link{scribeArg} in \\code{args}.  This method
    is called prior to execution in \\code{$parse()} and does not run
    \\code{arg$execute}"
    ca_resolve(.self)
  },

  parse = function() {
    "Call \\code{$resolve()}, run each \\link{scribeArg}'s \\code{execute}
    function, and return a named \\code{list} of parsed values from each
    \\link{scribeArg} in \\code{args}"
    ca_parse(.self)
  },

  get_input = function() {
    "Retrieve \\code{input}"
    ca_get_input(.self)
  },

  set_input = function(value) {
    "Set \\code{input}.  Note: when called, \\code{resolved} is (re)set to
     \\code{FALSE} and values need to be parsed again.

    \\describe{\\item{\\code{value}}{Value to set}}
    "
    ca_set_input(.self, value = value)
  },

  get_values = function(
    empty = FALSE,
    super = FALSE,
    included = FALSE
  ) {
    "Retrieve \\code{values}
    \\describe{
      \\item{\\code{{empty}}}{If \\code{TRUE} returns empty values, too}
      \\item{\\code{super}}{If \\code{TRUE} also returns values from super args}
      \\item{\\code{included}}{If \\code{TRUE} also returns included default
        \\link{scribeArg}s defined in \\code{$initialize()}}
    }"
    ca_get_values(.self, empty = empty, super = super, included = included)
  },

  set_values = function(i = TRUE, value) {
    "Set \\code{values}

    \\describe{
      \\item{\\code{i}}{Index value of \\code{working} to set}
      \\item{\\code{value}}{The value to set}
    }"
    ca_set_values(.self, i = i, value = value)
  },

  get_args = function(included = TRUE, super = FALSE) {
    "Retrieve \\code{args}

    \\describe{
      \\item{\\code{included}}{If \\code{TRUE} also returns included default
        \\link{scribeArg}s defined in \\code{$initialize()}}
      \\item{\\code{super}}{If \\code{TRUE} also returns super args}
    }"
    ca_get_args(.self, included = included, super = super)
  },

  add_argument = function(
    ...,
    action = arg_actions(),
    default = NULL,
    convert = scribe_convert(),
    n = NA_integer_,
    info = NULL,
    options = list(),
    stop = c("none", "hard", "soft"),
    execute = invisible
  ) {
    "Add a \\link{scribeArg} to \\code{args}

    \\describe{
      \\item{\\code{...}}{Either aliases or a \\link{scribeArg}.  If the latter,
        all other arguments are ignored.  Note that only the first value
        (\\link{..1}) is used.}
      \\item{\\code{action}, \\code{options}, \\code{convet}, \\code{default},
        \\code{n}, \\code{info}, \\code{stop}, \\code{execute}}{See
        \\code{\\link[=new_arg]{new_arg()}}}
    }"
    ca_add_argument(
      self = .self,
      ...,
      action = action,
      default = default,
      convert = convert,
      n = n,
      info = info,
      options = options,
      stop = stop,
      execute = execute
    )
  },

  set_description = function(..., sep = "") {
    "Set the value of \\code{description}

    \\describe{
      \\item{\\code{...}}{Information to paste into the description}
      \\item{\\code{sep}}{\\code{character} separate for \\code{...}}
    }"
    ca_set_description(.self, ..., sep = sep)
  },

  add_description = function(..., sep = "") {
    "Add a value to \\code{description}

    \\describe{
      \\item{\\code{...}}{Information to paste into the description}
      \\item{\\code{sep}}{\\code{character} separate for \\code{...}}
    }"
    ca_add_description(.self, ..., sep = sep)
  },

  get_description = function() {
    "Retrieve \\code{description}"
    ca_get_description(.self)
  },

  set_example = function(x = character(), comment = "", prefix = "$ ") {
    "Set the value of \\code{examples}

    \\describe{
      \\item{\\code{x}}{A code example as a \\code{character}}
      \\item{\\code{comment}}{An optional comment to append}
      \\item{\\code{prefix}}{An optional prefix for the example}
    }"
    ca_set_example(
      self = .self,
      x = x,
      comment = comment,
      prefix = prefix
    )
  },

  add_example = function(x, comment = "", prefix = "$ ") {
    "Add a value to \\code{examples}

    \\describe{
      \\item{\\code{x}}{A code example as a \\code{character}}
      \\item{\\code{comment}}{An optional comment to append}
      \\item{\\code{prefix}}{An optional prefix for the example}
    }"
    ca_add_example(
      self = .self,
      x = x,
      comment = comment,
      prefix = prefix
    )
  },

  get_examples = function() {
    "Retrieve \\code{examples}"
    ca_get_examples(.self)
  }
)

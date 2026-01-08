# upstreamer

A (WIP) tool for managing the upstreaming process of declarations.

## Features

- `@[upstreamed]` tag: After making a PR to `dependency`, one
  tags all declarations contained in the PR with `@[upstreamed <dependency> <pr-number>]`.
  After bumping the repository, one can then use the command `lake exe upstreamer` to
  check if any declaration tagged with `@[upstreamed]` is now contained in the
  version used in the project.

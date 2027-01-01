# cql — Clinical Quality Language

[![CI](https://img.shields.io/github/actions/workflow/status/oloveluck/cql/docs.yml?branch=main&label=CI)](https://github.com/oloveluck/cql/actions/workflows/docs.yml)
[![raco pkg install cql](https://img.shields.io/badge/raco_pkg_install-cql-aa00ff)](https://pkgs.racket-lang.org/package/cql)
[![Documentation](https://img.shields.io/badge/read-documentation-blue)](https://oloveluck.github.io/cql/)
[![MIT License](https://img.shields.io/badge/license-MIT-green)](https://github.com/oloveluck/cql/blob/main/LICENSE)

> One of the [FHIR languages](https://github.com/oloveluck/fhir), a set of small languages for health
> data, built for people and AI agents: write clinical logic once, and run it over patient records.

[CQL](https://cql.hl7.org/) is the language health care writes clinical logic in: quality measures,
decision-support rules, cohort definitions. This package runs it. You write a library of named
definitions, run it over a patient's record, and get each definition's answer; a mistake in the
library is reported at its line.

```
$ cql adults.cql --data patient/ --define "Adult Female" --define "Tested" --define "Highest HbA1c"
Adult Female: true
Tested: true
Highest HbA1c: 9.4
```

It reads FHIR data (R4; R5 and the R6 ballot through models made here), QI-Core and US Core, QDM, or
a data model you describe, and computes quality measures over them.

## Install

```bash
curl -fsSL https://raw.githubusercontent.com/oloveluck/fhir/main/install.sh | sh
```

This installs `cql` and the [rest of the FHIR tools](https://github.com/oloveluck/fhir) as native
binaries, for Linux (x86-64) and macOS. For Racket,
`raco pkg install --auto cql` installs it as a package, and the command is `raco cql`.

## Documentation

**[oloveluck.github.io/cql](https://oloveluck.github.io/cql/)**: a first example explained line by
line, how to write a library, measures, data models, and the reference.

- For agents: [guide.md](guide.md), a cheat sheet and recipes, each one tested; and the
  [cql skill](.claude/skills/cql/SKILL.md).
- How well it works (1817 of the 1823 tests in HL7's CQL suite, and published measures over their
  own test patients): [TESTING.md](TESTING.md).
- How it is built: [CLAUDE.md](CLAUDE.md).

License: MIT.

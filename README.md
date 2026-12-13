# cql — Clinical Quality Language

> Part of [fhir](https://github.com/oloveluck/fhir), a toolkit for AI agents on FHIR: an
> agent reads and writes FHIR's languages, and the JSON is what they compile to. A CQL library is
> 13% of the tokens of the ELM it compiles to; a mistake is one line, at its place, with what
> would fix it.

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

Build the [fhir family's tools](https://github.com/oloveluck/fhir#install) once; `cql` is one of
them. With Racket, `raco cql` is the same command.

## Documentation

**[oloveluck.github.io/cql](https://oloveluck.github.io/cql/)**: a first example explained line by
line, how to write a library, measures, data models, and the reference.

- For agents: [guide.md](guide.md), a cheat sheet and recipes, each one tested; and the
  [cql skill](.claude/skills/cql/SKILL.md).
- How well it works (1820 of the 1823 tests in HL7's CQL suite, and published measures over their
  own test patients), and how fast beside the other open-source CQL engines (a measure's case in
  0.8 ms, where the Java engine takes 8.6 and the JavaScript one 71): [TESTING.md](TESTING.md).
- How it is built: [CLAUDE.md](CLAUDE.md).

License: MIT.

# Telephone number metadata

Telephone validation is pure Haskell in `Baerbel.Core.PhoneNumber`. The shared
`config/phone-numbers.json` contains the same libphonenumber 9.0.42 metadata as
the former Python baseline, with the upstream URL and XML SHA-256 under
`metadata`. The runtime loads this reference file beside the supplied global
configuration; it is shared application data, not user credentials or state. Regular expressions are compiled when the
validator is constructed at application startup and shared across calls;
regex-tdfa constructs its matching automata lazily on first use.

The validator preserves country-code and shared-region selection, national
number lengths, restricted-type precedence and canonical-prefix rejection.
Only fixed-line, mobile and fixed-or-mobile numbers are permitted. Numbers
that libphonenumber would silently repair, including domestic trunk prefixes,
are rejected. The C++ bridge, libphonenumber, protobuf and Abseil are no longer
build or runtime dependencies. The libphonenumber Apache-2.0 notice is retained
for the reference metadata.

The metadata was converted from libphonenumber's
`resources/PhoneNumberMetadata.xml` by `scripts/update-phone-metadata.py`, a
Python converter retired with Python; commit `300691b` still holds it. It
recorded source provenance and
rejected unsupported regex/transform syntax instead of silently changing it.
It translated digit classes and noncapturing groups to POSIX extended regexes,
including the adjusted group indices used by national-prefix replacements.
Country-specific rules remain data, rather than Haskell branches.

`test/fixtures/phone_numbers.json` retains 864 public Python library examples
and malformed/restricted cases. Before removing the native bridge, the pure
validator also matched the existing 9.0.42 C++ implementation on 1,236,669
unique generated cases: 148,339 permitted, 174,997 restricted, 913,333 invalid.
The differential included examples across every metadata territory and number
type, digit substitutions, truncations, added prefixes and seeded samples from
number patterns. No mismatches were found. This is broad compatibility
evidence, not proof for every possible number; repeat a differential check
when changing metadata or regex interpretation.

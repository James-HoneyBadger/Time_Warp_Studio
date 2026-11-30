# Honey Badger security baseline

This repository adopts [HBSS 1.0](https://github.com/James-HoneyBadger/James-HoneyBadger/blob/main/SECURITY-STANDARD.md) as a prospective engineering standard, not a security certification.

**Initial review tier:** 2 (reassess as capabilities change).

## Project review focus

Review applicable input, execution, dependency and release trust boundaries in proportion to actual functionality.

## Development and release

- Follow applicable HBSS controls when changing functionality.
- Preserve existing stronger controls and project-specific security policies.
- Record test and scanner evidence, unresolved risks and unavailable checks before release.
- Do not publish secrets, sensitive findings or unverified security claims.
- Maintainer approval is required for release; this document does not assert qualification.

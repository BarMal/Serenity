# Security policy

## Reporting a vulnerability

Please report security problems privately through GitHub's private vulnerability reporting:
[Report a vulnerability](https://github.com/BarMal/Serenity/security/advisories/new) (the **Security** tab, then
**Report a vulnerability**). Do not open a public issue, pull request or discussion for one.

A useful report says which version or build you used, how to reproduce the problem, and what an attacker could do with it.

Reports are answered as soon as they can be, but there is no promised response or fix time.

## Supported versions

Only the latest release is supported. Fixes are not backported to older releases.

## Scope

In scope: Serenity itself, the jars and app images published on the
[releases page](https://github.com/BarMal/Serenity/releases), and the runtime dependencies they ship (listed in each
release's `Serenity.cdx.json`).

Out of scope:

- your own configuration, such as settings files you write or edit;
- third-party plugins.

## Dependency scanning

A weekly workflow (`.github/workflows/security-scan.yml`) checks the shipped runtime dependencies, and the Java
runtime bundled in each published app image, against the [OSV](https://osv.dev) database and fails on any advisory at CVSS 7.0 or above, or without a score.

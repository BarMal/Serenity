# Security policy

## Reporting a vulnerability

Please report security problems privately through GitHub's private vulnerability reporting:
[Report a vulnerability](https://github.com/BarMal/Serenity/security/advisories/new) (the **Security** tab, then
**Report a vulnerability**). Do not open a public issue, pull request or discussion for one.

A useful report says which version or build you used, how to reproduce the problem, and what an attacker could do with it.

Reports are answered as soon as they can be, but there is no promised response or fix time.

## Supported versions

Only the current `desktop-latest` build is supported. It is the only release, and each nightly build replaces it; a fix
ships in the next build, and older builds are not patched.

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
It also fails when the Skia that Serenity's Skiko build pins is more than two milestones behind the Skia of the newest
Skiko release. As of 2026-12-26 that is the scan's only failure (Skia m153 against m158); it clears with the Skiko
0.158 upgrade ([#2916](https://github.com/BarMal/Serenity/pull/2916)). Open findings are tracked in a single issue the scan opens and updates.

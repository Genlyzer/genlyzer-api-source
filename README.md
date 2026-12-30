# Genlyzer API

This repository publishes the Genlyzer API source used by the browser-only
Genlyzer UI. Genlyzer users and researchers can inspect how the API handles
requests and serves shared reference data.

All user data analysis (count-matrix parsing, DESeq2, GSEA, exploration,
correlation, and plotting) runs in the browser. This API does not accept or
store user datasets, analysis sessions, or calculation jobs.

## Source-release scope

The API source, tests, OpenAPI contract, and maintainer deployment automation
are included. The UI, annotation databases and population scripts, VPS
systemd/nginx configuration, server secrets, and runtime data are excluded.
The API uses locally provisioned annotation databases; this source copy does
not include those databases. This repository is intended for code inspection,
not as a self-contained installation or reproduction package.

## Endpoints

- `GET /v1/versions` — returns database and software version information used
  by the UI footer.
- `GET /v1/build-info` — returns deployment build metadata.
- `GET /v1/gene-info` — returns compact gene annotations for one supported
  organism (`Mus musculus`, `Homo sapiens`, or `Arabidopsis thaliana`).
- `GET /v1/gene-sets` — returns reference gene sets for one supported organism
  and whitelisted collection used by browser-local GSEA.

The `gene-info` and `gene-sets` endpoints require a valid Supabase access token
in the `Bearer Authorization` header. Missing auth configuration or an
unavailable auth service fails closed rather than serving reference data.

The relevant implementation is primarily in:

- `api/server.R` — server setup and startup checks.
- `api/routes/reference.R` — reference-data and metadata routes.
- `api/helpers/` — authentication, reference-data, version, build-info, CORS,
  and error helpers.
- `openapi.yaml` — API contract.

## Data handling and privacy boundaries

For the in-browser workflows no user data is uploaded to the server. A bearer
JWT authorization token is sent in the header of gene annotation and gene-set
requests. These requests contain only the organism (and collection) selection;
the server returns shared reference data and does not accept user genes or
expression values.

The API stores no request bodies, analysis inputs, or results. Errors and
startup diagnostics do not log uploaded values (there are none), tokens, or
full request headers.

## Verifying a deployed build

`GET /v1/build-info` reports optional build metadata supplied to the API
process:

- `GENLYZER_SOURCE_REVISION`: full Git commit hash (40 or 64 hexadecimal
  characters).
- `GENLYZER_ARTIFACT_DIGEST`: immutable artifact digest in
  `sha256:<64 hexadecimal characters>` format.
- `GENLYZER_BUILD_PROVENANCE_URL`: HTTPS URL to the GitHub Actions run that
  built and attested the artifact.
- `GENLYZER_BUILD_TIMESTAMP`: optional UTC timestamp.

The API systemd unit reads these values from `/etc/genlyzer/build-info`; the
deployment script writes that file after checking the artifact digest. The
endpoint marks metadata complete when the revision, digest, and provenance
URL are well-formed. It does **not** verify the signature, inspect its own
executable/source, or independently prove that the claimed artifact is still
running. Treat the response as a convenient identifier, not proof.

On pushes to `main`, the workflow runs tests, packages the API source, creates
a signed GitHub artifact attestation, and waits for approval in the
`production` environment before deploying that same artifact without
rebuilding it. The VPS deployment script checks the artifact digest, verifies
that the restarted API process inherited its Supabase auth configuration, and
rolls code back if health checks fail. Because this repository is public,
GitHub artifact attestations are enabled. Verify the attestation independently
against the downloaded workflow artifact with GitHub's `gh attestation verify`
command, and compare the artifact digest with `/v1/build-info` and the
deployment run. A digest reported only by the application is not independent
proof.

## Tests

API-focused tests are in `api/tests/`. They cover build metadata, reference
gene-info and gene-set payloads, auth fail-closed behavior, and error-response
logging. GitHub Actions runs these tests on pull requests and pushes to `main`;
the workflow parses the R source and OpenAPI YAML before executing the test
scripts. The tests do not require the annotation database files. Production
deployment is only considered for a push to `main`, after tests pass and a
reviewer approves the `production` environment.

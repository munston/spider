google-cloud-console

This project provides a small Haskell static-site generator and gcloud integration to emulate the AWS host workflow.

Commands (from project root):

- `cabal run google-cloud-console -- generate`
  Generates `dist/` with `index.html`, `login.html`, `account.html`, and copies `static/auth.js`.

- `cabal run google-cloud-console -- deploy-bucket`
  Uploads `dist/` to the GCS bucket specified in `GCLOUD_BUCKET` environment variable using `gsutil`.

- `cabal run google-cloud-console -- list-instances`
  Runs `gcloud compute instances list` to show compute instances in your project.

- `cabal run google-cloud-console -- ssh <instance>`
  Opens an SSH session to the named compute instance (requires gcloud SSH setup).

Integration notes:

- Provide a service account key and set `GCLOUD_KEYFILE` or run `gcloud auth login`/`gcloud auth activate-service-account` manually.
- Ensure `gsutil` is available (installed as part of the Cloud SDK).
- `run\deploy-site.bat` wraps `generate` + `gsutil rsync`. It shims to `llambda-builds deploy-site`, which runs the vendored `googlecloudconsole` binary rather than `cabal run`. The `llambda-builds` gadget owns site deployment and management; site shipping is deliberately not an Elliot operation.

Security:

- Do not check your service account key into git. Use `.env` and ensure `.gitignore` excludes it.

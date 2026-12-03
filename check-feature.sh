#!/usr/bin/env bash
# team-solve verdict for template-backend-jinja T1 (brief: cl-stack
# docs/capabilities/template.md). Run from the checkout root. Dependencies come
# from GHCR through cl-repo; the test-op runs template-backend-jinja/tests (Rove).
set -euo pipefail
cd "$(dirname -- "$0")"
exec cl-repo test --system template-backend-jinja "$@"

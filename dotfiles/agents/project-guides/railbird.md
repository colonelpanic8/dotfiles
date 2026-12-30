# Railbird constellation

## Scope
- Use this guide for railbird backend, app, website, marketing and social media work.

## Name
- Always write the brand in lowercase, "railbird", in anything people see:
  titles, videos, marketing copy, even at the start of a line.

## Marketing assets
- Reuse the approved artwork when updating a placement. The current app and
  Page profile use `branding/app-icon.svg` in railbird-mobile. The v2 launch
  pairs lowercase “railbird” with `branding/v2/launch-mark-on-blue.svg` on
  the right. Preserve the original paths, colors and type. A request for a
  sharper export or a different crop keeps the existing design.
- Follow the shared image and video quality guidance in `../AGENTS.md`.
  Go back to the original vectors, type and full-resolution footage for each
  placement. Check the delivered Page cover, avatar, ad or Reel on desktop and
  mobile, including platform compression and cropping.

## Related packages/projects (trigger list)
- If any of these names are mentioned, open this guide for context.
- `railbird`: primary backend/main railbird repository.
- `railbird-mobile`: primary mobile app repository.
- `railbird2`: alternate/new-generation backend repo.
- `railbird-mobile2`: alternate/new-generation mobile repo.
- `railbird-docs`: documentation repository.
- `railbird-landing-page`: marketing/landing site repository.
- `railbird-alert-tuning`: alert/tuning and operational experimentation repo.
- `railbird-agents-architecture`: architecture notes/prototypes for agent workflows.

## Symlink targets
- `./project-links/railbird` -> primary railbird repo.
- `./project-links/railbird-mobile` -> railbird mobile app repo.

## Discovery hints
- Start from `~/projects`.
- Common backend location is `~/projects/railbird`.
- Mobile repo often also lives under `~/projects`, but name/path may vary by machine.

## Read-first docs
- `./project-links/railbird/README.md`
- `./project-links/railbird-mobile/README.md` (if present)

## GKE access
- Use the `ivan@railbird.ai` gcloud account for railbird GKE. The active
  gcloud account (`ivanmalison@gmail.com`) has no RBAC in `railbird-dev-api`,
  so `just kube ...` fails with Forbidden.
- Don't switch gcloud's global account (other sessions share it). Pass a token:
  `kubectl --kubeconfig "$RB_SECRET_KUBECONFIG_YAML" --context railbird-gke -n railbird-dev-api --token "$(gcloud auth print-access-token --account=ivan@railbird.ai)" ...`
  inside `direnv exec` in the railbird repo.

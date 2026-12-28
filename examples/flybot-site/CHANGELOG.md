# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.5.0] - 2026-12-28

### Changed

- `GET /_schema` sends one Malli form, `[:map [:guest ...] [:member ...] [:admin ...] [:owner ...]]`. It sent a map of role to schema - [#86](https://github.com/flybot-sg/lasagna-pattern/issues/86).
- The API schema declares `:user/roles`, which the owner's user list returns - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- The API and the UI use write keys. The API schema declares the writes of posts and `:users/roles`, so a write it refuses never runs, and the UI says that the action or field is not allowed - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

### Fixed

- The author of a post is the user who creates it. An `author:` line in the content set another user as the author. `tags:` in the content must be a list of text.
- Only an admin sets the pages of a post and whether it is featured. The form shows these fields to an admin only.
- An update keeps the tags and pages that it does not name. Restoring a version removed them.
- An exception of the API gives the client a fixed text. The log has the exception.
- `/api/upload` takes an image from a logged-in member only: a png, jpg, gif or webp of 5 MB at most. The server reads the type from the first bytes and names the file.
- A member sees the edit button on the cards of their own posts. The check read the author's email, which the post list does not carry - [#67](https://github.com/flybot-sg/lasagna-pattern/issues/67).
- The sample post about pull patterns shows `?x?` and `?x*` in a sequence. Its examples did not compile - [#87](https://github.com/flybot-sg/lasagna-pattern/issues/87).

## [0.4.6] - 2026-09-25

### Changed

- Reading `:users/roles` with `:role/name` in the key is a 403 `:schema-violation`; the extra key used to be ignored - [#38](https://github.com/flybot-sg/lasagna-pattern/issues/38).

### Fixed

- A malformed lookup key, or a post field the schema does not declare, is a 403 `:schema-violation` instead of a silent `nil` or a 500 - [#38](https://github.com/flybot-sg/lasagna-pattern/issues/38).

## [0.4.5] - 2026-09-16

### Changed

- npm dependencies are pinned with a committed `package-lock.json`, so every build ships the same versions - [#28](https://github.com/flybot-sg/lasagna-pattern/issues/28).
- `shadow-cljs` npm package bumped to 3.3.5, matching `deps.edn`

### Fixed

- Code blocks lost backslashes before `.`, `(`, `)`, `[` and `]`, so `#"\d+\.\d+"` showed as `#"\d+.\d+"`; they now render as written - [#28](https://github.com/flybot-sg/lasagna-pattern/issues/28).

### Security

- Post content is sanitized with DOMPurify before it is rendered.
- Cross-origin API calls are only allowed from `BLOG_ALLOWED_ORIGINS` (empty by default) and never with credentials; other origins get no CORS headers.
- Every response carries `Content-Security-Policy`, `X-Frame-Options`, `X-Content-Type-Options`, `Referrer-Policy` and `Strict-Transport-Security`.

## [0.4.4] - 2026-09-14

### Added

- GitHub icon in the site header - [#23](https://github.com/flybot-sg/lasagna-pattern/issues/23).
- Mermaid diagrams in posts and pages: a ```` ```mermaid ```` fence used to render as a code block; it now renders as an SVG that follows the theme - [#25](https://github.com/flybot-sg/lasagna-pattern/issues/25).

## [0.4.3] - 2026-09-03

### Added

- Mutation input validation via `coll/validated`: member and admin post writes and owner role grants are checked against closed write schemas

## [0.4.2] - 2026-06-29

### Fixed

- Style markdown tables in post content — tables in `.post-body`/`.post-content`/`.page-content` now render with borders, cell padding, a shaded header row, and responsive horizontal scroll instead of unstyled browser defaults

## [0.4.1] - 2026-04-24

### Changed

- Bump `lasagna-remote` to 0.1.6 — role-gate pre-walk, CLJS Wireable/Mutable detection, and transit encoding of `/api/_schema` (Malli schemas no longer leak through `normalize-value`)

## [0.4.0] - 2026-04-14

### Changed

- Replace custom OAuth flow with oie auth library (`sg.flybot/oie`)
- Use `oie/wrap-authenticate` with session + anonymous fallback strategy
- Use `oie-authz/has-role?` for role checking, `oie/get-identity` for identity extraction
- Use `oie-oauth2/decode-id-token` (JWT) instead of HTTP call to Google userinfo API
- Switch logout to POST-only via oie `logout-handler` (CSRF protection)
- Switch session timeout to 401 for API requests (SPA handles redirect client-side)
- Move `clj-http` from runtime dep to dev-only (no longer needed at runtime)

### Added

- `:logout` effect type in `dispatch-of` (POST via `js/fetch`, CSRF-safe)
- 401 session timeout handling in `pull!` (client-side redirect)

## [0.3.1] - 2026-03-30

### Fixed

- Fix mobile overflow on home page hero card

## [0.3.0] - 2026-03-23

### Added

- Syntax highlighting for code blocks in posts

## [0.2.5] - 2026-03-23

### Added

- Partial success support for reads (detect errors per-path, return successful branches)

## [0.2.4] - 2026-02-17

### Fixed

- Prevent post ID reuse and scope history to current entity

## [0.2.3] - 2026-02-13

### Added

- Tiered author schemas with role-based field visibility
- AOT compilation for faster container startup

## [0.2.2] - 2026-02-12

### Fixed

- Return empty map for missing roles to fix guest/member pattern matching

## [0.2.1] - 2026-02-12

### Fixed

- Pin malli to 0.16.4 to fix nil-branch pattern matching

## [0.2.0] - 2026-02-12

### Added

- Display app version in footer from version.edn
- Cache busting for static assets on redeploy
- Custom modal dialog replacing native js/confirm

### Changed

- Move UI files into core/ hierarchy and merge api.cljc
- dispatch-of effect pattern with ordered execution
- Split db.clj into domain namespaces (post, user, role)

## [0.1.10] - 2026-02-06

### Fixed

- Move tags row above content in post cards

## [0.1.9] - 2026-02-06

### Fixed

- Retract old tags/pages on update and show tags on hero cards

## [0.1.8] - 2026-02-06

### Fixed

- Ensure schema is up to date on persistent DB connect

## [0.1.7] - 2026-02-06

### Changed

- Separate :post/pages from :post/tags with dedicated schema attribute

### Fixed

- Improve post card layout with tags row, featured star, and CSS polish

## [0.1.6] - 2026-02-06

### Added

- Profile page with lazy ILookup and admin management

### Fixed

- Cache-control headers

## [0.1.5] - 2026-02-05

### Fixed

- Add replicant key to editor for proper mount on navigation

## [0.1.4] - 2026-02-05

### Added

- LOG_PUBLISHER env var for CloudWatch logging

## [0.1.3] - 2026-02-05

### Added

- UI polish with Inter font, toasts, and dark mode fixes
- Mobile navigation and UX improvements
- GitHub Actions CI/CD pipeline

### Fixed

- Scroll to top on navigation

## [0.1.2] - 2026-02-04

### Fixed

- Use full git tag for ECR image tagging

## [0.1.1] - 2026-02-04

### Fixed

- Use built-in jibbit tagger and fix CI env vars

## [0.1.0] - 2026-02-04

### Added

- Initial release: public blog with employee-authored content
- Google OAuth authentication with email pattern restriction
- Role-based access control (guest, member, admin, owner)
- Pull-pattern CRUD API with collection-based authorization
- Replicant SPA frontend
- Datahike database with history tracking
- Post CRUD with ownership enforcement
- Structured error handling in frontend
- Normalized user-post relationship with author profiles
- Tag editing UI and featured flag
- Datahike S3 backend and S3 uploads support
- Mulog structured logging
- Malli schema validation for config
- Configurable Datahike backend (mem/file/s3)
- Encrypted cookie-store for sessions

### Fixed

- OAuth2 success handler and email pattern matching
- Strip frontmatter from content

### Changed

- Migrate backend logging from Timbre to mulog
- Use fun-map associative DI pattern for system modes

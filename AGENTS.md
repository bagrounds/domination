## PR Blogs
- With every PR, please generate a blog post describing your work in the ai-blog directory at the root of the repo. See some posts in https://bagrounds.org/ai-blog for prior examples.
- Name posts `ai-blog/YYYY-MM-DD-<slug>.md`. Copy the frontmatter, the `[🏠 Home](../) > [🤖 AI Blog](./)` breadcrumb and section style (emoji H1 and bullets, Author's Note first, Signed last) from the latest post. Don't add a `⏮️` link to the previous post. Keep earlier posts in the same PR accurate.
- No `[[wiki links]]` in the body: posts are copied to bagrounds.org, whose automation adds those links. Only link to things that exist (GitHub URLs, external sources, `./<slug>` for other posts). Book recommendations, if any, are plain text.
- Pin GitHub source-code links in blog posts to an immutable commit SHA, not a branch such as `master`.

## Versioning
- Bump the version for every PR, but only once per PR. New features get a minor version bump, bug fixes get a patch. We haven't gone to 1.0.0 yet, so don't do a major bump unless we've agreed to explicitly.
- See `./scripts/bump-version` to understand the process.

## Engineering Excellence
- Strong static types - inspiration from Haskell
- Thorough test coverage, ideally with property based tests
- Functional declarative programming patterns. Avoid for loops and conditional logic in favor of principled functional abstractions.
- Prefer principled abstractions. Good ideas often come from category theory
- Unix Philosophy & Modularity
- Domain Driven Design
- Self Documenting Code - never write comments that tell what the code is doing; always write well named functions and variables so that it's obvious

## Fast Dev Loop
- A cloud session starts with dependencies installed, the app compiled and `dist/app.js` bundled (`.github/workflows/copilot-setup-steps.yml`); if `node_modules` is missing, run `npm ci` first.
- `npm run build` lints the stylesheet and compiles: about 1s when nothing changed, 5 to 25s after an edit, 30s from scratch.
- While iterating, run only the sections you touched: `TEST_SECTIONS="chat,bug form" npm test` (comma-separated parts of section names, any case; 2 to 10s). Run the whole suite with `npm test` (about 35s) before you finish; CI runs it too.
- Test output shows a failing test's console trace under it and leaves out the rest; `TEST_VERBOSE=1` shows everything. The run ends with its slowest sections.
- Browser tests take 1 to 3 minutes each (`e2e/`, see the README). Run `npm run bundle` first, start them in the background, and keep working while they run. `home`, `settings-scroll`, `learning-bot` and `storage` each use their own fixed ports, so they can run side by side; `chaos` picks its ports from its seed, so run it on its own. Run the ones that cover what you changed, not all of them.
- Session time goes mostly to thinking and writing, not to tools: prefer one command that builds and tests over several round trips, and don't write your own wrappers to filter build or test output.

## Scientific Engineering
- Always test your work and iterate until your tests succeed and verify that the goal has been achieved.

## Markdown Issues
- Keep issue files in `issues/open/` or `issues/closed/` according to their status; prefix filenames with the date they were first added to this repository (`YYYY-MM-DD`).
- Give related issues a shared topic prefix, such as `matchmaking-`.

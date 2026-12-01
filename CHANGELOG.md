# Changelog

This file records user-visible Chirp changes from 2026-08-01 onward. Earlier history remains available in Git.

## Unreleased

### Breaking Changes

- Replace `twitter-cli` with a native Emacs X backend adapted from [`emacs-apps/chirp`](https://github.com/emacs-apps/chirp); sign in with `M-x chirp-login` via local browser import, clipboard cURL/Cookie, `auth-source`, or environment variables.
- Rename `chirp-home` to `chirp`.
- Replace tweet and notification divider lines with blank spacing; remove obsolete `chirp-tweet-separator` and `chirp-tweet-separator-indent` settings.
- Remove the external website scraper (`chirp-link-card-prefetch-enabled`, `chirp-link-card-prefetch-concurrency`, `chirp-link-card-fetch-timeout`); Chirp now displays the website card supplied by X when `chirp-link-card-max-per-tweet` is positive.

### Added

- Native X signing (`X-Client-Transaction-Id`) across GraphQL, REST, and media upload endpoints, in-process GnuTLS Chromium cookie decryption, and `chirp-x-query-id-overrides` / `chirp-x-feature-overrides` / `chirp-x-field-toggle-overrides` for API rotations.
- Dedicated per-account buffers for Home, Following, and pinned timelines (`x h` to switch, `x s` to pin topics/lists/communities, `x M` for owned/followed lists) with preserved reading position across switches.
- Automatic pagination when scrolling near the end of timelines, bookmarks, searches, lists, profiles, threads, notifications, and follower lists (`chirp-auto-load-distance`, or `N` manually).
- Search (`/` with history), Notifications (`i`, optional `chirp-notifications-mode` desktop alerts), and profile Replies/Highlights/Media/Likes/Followers/Following views, with `S-TAB` / `x TAB` (or `TAB` outside expandable posts) to cycle view tabs.
- Open `x.com`, `twitter.com`, `fixupx.com`, and `fxtwitter.com` links via `M-x chirp-open-url` or `browse-url-handlers` in a separate window.
- Reorganized single-key actions (`l`, `R`, `B`, `c`, `r`, `Q`, `t`, `a`, `f`, `m`, `D`, `y`, `o`, `i`, `TAB` to expand/collapse **Show more**), context-aware `x` / `?` actions menu (`x +`, `x e`, `x S`, `x k` and `x d` with confirmation, `x @`, `x O`), mouse-click targets on actions/handles/hashtags/links/media, and inline or automatic translation (`t` and `chirp-auto-translate-except`).
- Group related tweets under one heading at the end of a thread, including across pages.
- Improved compose workflow: split-window draft preservation, weighted length with long-post routing, image-only posts, `@handle` completion, clipboard image paste (`C-c C-v` on macOS, Linux, and Windows), and `x v` to open the confirmed post.
- Inline media & X Article improvements: gapless uniform-height thumbnail strips (`chirp-media-strip-max-width`, `+N` overflow badge, video durations, zoom-aware reslicing), clipboard photo copy (`c`/`w` on macOS, Linux, and Windows), folded long posts behind **Show more**, and formatted X Article rendering including Markdown code blocks and responsive tables.
- Editable reply spam filters and personal content mutes (`x S` to add, `x F` to edit both scopes in plain text with local overrides to built-in defaults, anti-evasion normalization, `host:` / `&&` / `/regexp/` syntax, and expandable filtered replies).
- Blue verification badges beside account names (`chirp-show-premium-badges`) and `chirp-link-face` accent color for themes that only underline links.
- Upgraded card and thread visuals: subtle tinted card surfaces and colored left rails (`▎`) for quoted tweets (with 16px mini-avatars), link cards (`↗ domain`), X Article cards, and compose targets, vertical thread/reply connectors (`│`), focal post accent rail and `Replies` divider in threads, and adaptive graphical entry hairlines (`chirp-show-entry-separators`).
- Automatic media disk-cache pruning (`chirp-media-cache-max-bytes`, 256 MiB default) and in-memory caching for decoded image sizes, SVG thumbnails/avatars/icons, display metrics, and credentials.

### Fixed

- Add consistent 0.25-line vertical spacing between adjacent text and graphical media blocks (inline images, link cards, X Article covers, avatar rows, and compose attachment previews) without inserting extra blank lines or breaking gapless image slices.
- Fix cache eviction FIFO ordering, idle redraw timer coalescing, minor-mode preservation across redraws, media-viewer partial-redraw fallback, async block confirmation inside HTTP callbacks, and incremental single-post redraws for likes/reposts/bookmarks/translations.
- Request `name=small` for timeline photo thumbnails while keeping `name=orig` for full-screen viewing and downloads, fetch single quoted tweets via `TweetResultByRestId`, decode JSON responses directly from retrieval buffers, and debounce interactive window-resize refits.
- Make `M-x chirp` work cleanly on fresh `use-package :vc` installs by placing libraries at the repository root and autoloading entry points.
- Preserve reading positions during incremental pagination, Likes/Bookmarks removal, For You refreshes, and incremental redraws as media, translations, and quotes arrive.
- Reuse HTTP connections for background image downloads via parallel `curl` with automatic fallback on older `curl` versions.
- Fix session isolation across account switches and environment credential changes (clearing caches, pending reads, block overrides, and last-sent state, and deferring async login prompts when a minibuffer is active).
- Harden error redaction, format-string safety, media download atomic writes, external subprocess protocol/argument restrictions, self-post spam exemptions, spam-rule encoding of comments/blank lines, and linear-time URL length counting on long posts.
- Display thread ancestor context above the focused reply, align post/profile/notification text with the avatar column, and separate read-only metrics (view counts, `Posts`/`Joined`) from clickable buttons.
- Recognize confirmed post IDs in partial GraphQL write responses, surface X rate-limit/quota headers, and report uncertain write outcomes without auto-retrying.

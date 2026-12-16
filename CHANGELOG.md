# Changelog

This file records user-visible Chirp changes from 2026-08-01 onward. Earlier history remains available in Git.

## Unreleased

## 0.3.0 — 2026-12-16

### Breaking Changes

- Chirp now requires Transient 0.7.0 or later for list menus. If you use Emacs 29, update Transient before upgrading Chirp. Emacs 30 includes a compatible version.
- Start a thread with `c` (formerly `x n`). Use `C-c /` (formerly `C-c C-n`) at the end of a post to add the next one. For custom bindings, replace `chirp-compose-thread` with `chirp-compose-post` and `chirp-compose-add-post` with `chirp-compose-split-post`.

### Added

- Manage your lists with `x g e`. Rename a list, edit its description, change its visibility, or delete it. Open Members or Followers from a list heading. In Members, press `x d` to remove someone from a list you own.
- In graphical Emacs, preview a profile with `SPC` or by hovering over a name or handle. Press `t` on a profile to translate the bio.
- Open an X article from its timeline preview with a click or `RET` to read it in post details.
- Track video uploads in the mode line. Search `*Messages*` for `Chirp video` to see how long each stage took.

### Changed

- Turn any post, reply, or quote draft into a thread. Press `C-c /` to split a long post at natural breaks or a shorter one at point. Mention completions now show avatars beside display names.
- Refresh For You with `g` to put new posts at the top and keep existing posts in order. Following now uses the full page returned by X and filters out duplicates.
- Show X’s unread count in the mode line and limit desktop alerts to unread activity. The default notification check interval is now 60 seconds, down from five minutes.
- Reuse connections across media upload chunks and report which chunk failed if an upload stalls.
- Load full-size photos in the background and open the viewer when ready. Use word motion to move between thumbnails.

### Fixed

- Restore replies and other write actions after X changed how its web client loads transaction IDs.
- Retry visible thumbnails automatically after temporary download failures.
- Open the quoted author’s profile with `RET` on their name or handle. Liking a post with point inside a quote now targets the enclosing post.

## 0.2.0 — 2026-12-07

### Breaking Changes

- Rename `chirp-compose-attach-image` to `chirp-compose-attach-media` and `chirp-compose-paste-image` to `chirp-compose-paste-media`. Update custom bindings that use the old names.

### Added

- Compose a thread with `x n`, add posts or split long text on demand, delete a divider to join posts, and attach media to individual posts.
- Attach or paste images and MP4, MOV, WebM, or MPEG-TS videos at the cursor. Continue typing after the attachment and delete or undo attachments with ordinary editing commands.
- Resume an open draft with its compose command, including replies and quotes on the same post.
- Copy a link from a post or its website card with `C-u y`. Plain `y` always copies the post URL.
- Browse grouped conversations in For You and Following. Follow a reply to its parent or use **More replies…** to open the original post and read the thread.

### Changed

- Reuse one thread buffer per account when opening posts and replies.
- Align follow, like, and repost notifications. Show a rounded thumbnail of the post’s own first attachment beside the notification text. Clicking the thumbnail opens the post.

### Fixed

- Keep a feed conversation together when a page ends partway through it. Refreshing preserves the selected card when the same post appears both on its own and in a conversation.
- Preserve reading position when switching thread tabs and loading more replies.
- Keep the saved session, filter rules, and clipboard attachments under `chirp-cache-directory` when you move it.
- Keep replies grouped with the conversation when the timeline skips a post by the same author.
- Continue through mixed photo and video galleries after playing a video.

## 0.1.0 — 2026-12-03

### Breaking Changes

- Replace `twitter-cli` with a native Emacs X backend adapted from [`emacs-apps/chirp`](https://github.com/emacs-apps/chirp); sign in with `M-x chirp-login` via local browser import, clipboard cURL/Cookie, `auth-source`, or environment variables.
- Rename `chirp-home` to `chirp`.
- Remove `chirp-tweet-separator` and `chirp-tweet-separator-indent`; text divider lines are replaced by blank spacing in terminals and an optional graphical separator line (`chirp-show-entry-separators`).
- Remove the external website scraper (`chirp-link-card-prefetch-enabled`, `chirp-link-card-prefetch-concurrency`, `chirp-link-card-fetch-timeout`); Chirp now displays the website card supplied by X when `chirp-link-card-max-per-tweet` is positive.

### Added

- Switch between Replies (`x g r`), Quote Tweets (`x g q`), and Retweets (`x g t`) in a thread.
- Mute or unmute an account on X with `x z`.
- Prefetch the focused timeline’s first page for manual refresh after an idle pause.
- Native X signing (`X-Client-Transaction-Id`) across GraphQL, REST, and media upload endpoints, in-process GnuTLS Chromium cookie decryption, and `chirp-x-query-id-overrides` / `chirp-x-feature-overrides` / `chirp-x-field-toggle-overrides` for API rotations.
- Dedicated per-account buffers for Home, Following, and pinned timelines (`x h` to switch, `x g a` to pin topics/lists/communities, `x g m` for owned/followed lists) with preserved reading position across switches.
- Automatic pagination when scrolling near the end of timelines, bookmarks, searches, lists, profiles, threads, notifications, and follower lists (`chirp-auto-load-distance`, or `N` manually).
- Search (`/` with history), Notifications (`i`, optional `chirp-notifications-mode` desktop alerts), and profile Replies/Highlights/Media/Likes/Followers/Following views, with `S-TAB` (or `TAB` outside expandable posts) to cycle view tabs.
- Open `x.com`, `twitter.com`, and common proxy links (`fixupx.com`, `fxtwitter.com`, `vxtwitter.com`, `fixvx.com`, `twittpr.com`) via `M-x chirp-open-url` or `browse-url-handlers` in a separate window.
- Reorganized single-key actions (`l`, `R`, `B`, `c`, `r`, `Q`, `t`, `a`, `f`, `m`, `D`, `y`, `o`, `i`, `TAB` to expand/collapse **Show more**), context-aware `x` / `?` actions menu (`x +`, `x g e`, `x s m`, `x k` and `x d` with confirmation, `x @`, `x s o`), mouse-click targets on actions/handles/hashtags/links/media, and inline or automatic translation (`t` and `chirp-auto-translate-except`).
- Group related tweets under one heading at the end of a thread, including across pages.
- Improved compose workflow: split-window draft preservation, weighted length with long-post routing, image-only posts, inline account completion with visible authors first, display names, and X search results cached across drafts and post link insertion (`C-c C-l`) with optional full-text preview in the picker, clipboard image paste (`C-c C-v` on macOS, Linux, and Windows), and `x v` to open the confirmed post.
- Inline media & X Article improvements: gapless uniform-height thumbnail strips (`chirp-media-strip-max-width`, `+N` overflow badge, video durations, zoom-aware reslicing), clipboard photo copy (`c`/`w` on macOS, Linux, and Windows), folded long posts in feeds and the full post in its thread, and formatted X Article rendering including Markdown code blocks and responsive tables.
- Editable reply spam filters and personal content mutes (`x s m` to add, `x s f` to edit both scopes in plain text with local overrides to built-in defaults, anti-evasion normalization, `host:` / `&&` / `/regexp/` syntax, and expandable filtered replies).
- Blue verification badges beside account names (`chirp-show-premium-badges`) and `chirp-link-face` accent color for themes that only underline links.
- Tinted cards with left accent bars for quoted posts (with mini-avatars), link cards, X Articles, and compose targets, plus thread ancestor connectors, a `Replies` divider in threads, and optional entry separator lines in graphical frames (`chirp-show-entry-separators`).
- Automatic media disk-cache pruning (`chirp-media-cache-max-bytes`, 256 MiB default; `M-x chirp-media-prune-cache` to prune manually).

### Fixed

- Keep point on the selected tab when switching thread or profile views.
- Reuse the cached X transaction script when Emacs receives HTTP 304 instead of failing the action.
- Show who the original post replied to when replying to it or quoting it.
- Disable `url-automatic-caching` for authenticated X requests while still allowing the public X transaction script to use Emacs's HTTP cache.
- Add vertical spacing between text and graphical media (inline images, link cards, X Article covers, avatar rows, and compose previews) without introducing blank lines or seams between image slices.
- Preserve active minor modes across redraws (such as `text-scale-mode` and `visual-line-mode`), avoid prompting for block confirmation inside HTTP callbacks, and redraw only the affected post on like, repost, bookmark, and translation updates.
- Reduce timeline bandwidth and redraw overhead by loading smaller thumbnails in feeds (keeping originals for full-screen viewing and downloads), fetching single quoted posts directly, caching media and credential lookups, and debouncing window-resize refits.
- Make `M-x chirp` work cleanly on fresh `use-package :vc` installs by placing libraries at the repository root and autoloading entry points.
- Preserve reading positions during incremental pagination, Likes/Bookmarks removal, For You refreshes, and incremental redraws as media, translations, and quotes arrive.
- Reuse HTTP connections for background image downloads via parallel `curl` with automatic fallback on older `curl` versions.
- Fix session isolation across account switches and environment credential changes (clearing caches, pending reads, block overrides, and last-sent state, and deferring async login prompts when a minibuffer is active).
- Harden error redaction, format-string safety, media download atomic writes, external subprocess protocol/argument restrictions, self-post spam exemptions, spam-rule encoding of comments/blank lines, and linear-time URL length counting on long posts.
- Enlarge the profile header avatar, put the follow button next to the handle, and show counts before their labels.
- Display thread ancestor context above the focused reply, align post/profile/notification text with the avatar column, and separate read-only metrics (view counts, `Posts`/`Joined`) from clickable buttons.
- Recognize confirmed post IDs in partial GraphQL write responses, surface X rate-limit/quota headers, and report uncertain write outcomes without auto-retrying.

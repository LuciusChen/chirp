# Changelog

This file records user-visible Chirp changes from 2026-08-01 onward. Earlier history remains available in Git.

## Unreleased

- Reorganize single-key shortcuts and the `x` / `?` actions menu: bind `TAB` to expand/collapse **Show more** (instead of switching timelines, which uses `x h`), add `S-TAB` / `x TAB` to cycle Profile, Notifications, and Top/Latest Search tabs unconditionally, bind `t` to translate, `a` to open the author profile, `f` to toggle follow, and `?` alongside `x` for the menu; move list management (`x +`, `x e`), content mute creation (`x S`), and blocking (`x k`, now with confirmation) into the menu, and add media, author, profile lookup (`x @`), and sign-out (`x O`) entries with context-aware enabling.

- Group related tweets under one heading at the end of a thread, including across pages.
- Reuse connections when fetching timeline images. Each preview appears as its download finishes.

- Paste screenshots and other clipboard images into drafts on Windows with `C-c C-v`.

- Give inline post links a theme accent color when the theme only underlines links.

- Make `M-x chirp` available on a fresh `use-package :vc` installation.

- Keep your reading position when removing a post from Likes or Bookmarks.

- Preserve X Article formatting and render embedded Markdown code blocks and tables in Emacs. Table cells preserve links and wrap when the window width or text size changes. Wide tables switch to labeled fields in narrow windows.

- Open your lists from the timeline menu with `x M`.
- Update individual entries as media, translations, and quoted posts arrive while reading.

- Show the repost icon before `retweeted by` above the original post.

- Fold long posts and quotes behind **Show more**. Use X’s preview when available and expand the full text and translation inline.

- Refit inline media slices when the buffer text size changes, preserve zoom across redraws, and keep media with its post in background windows.

- Show each video’s duration in the lower-left corner of its thumbnail, including while the preview loads.

- Show Like notifications with an avatar-sized heart followed by the liking users' avatars. Use a text heart in terminals and actionable user handles when avatars are hidden or images are unavailable, and keep terminal media as descriptive text entries.

- Show the selected profile's followers and followed accounts with their respective paginated X timelines.

- Align profile headers and follower/following cards with their author names using the timeline's display-only avatar gutter.

- Group timeline picker candidates under Home, List, Topic, and Community headings in completion interfaces such as Vertico.

- Switch between home and pinned timelines, and add X topics, lists or communities directly from the timeline menu.

- Replace `twitter-cli` with a native Emacs backend for X reads and writes. Sign in with `M-x chirp-login` using a local browser session or a copied X request. The backend was adapted from the [`emacs-apps/chirp` fork](https://github.com/emacs-apps/chirp).

### Breaking Changes

- Posts and notifications now use blank spacing. Remove the obsolete `chirp-tweet-separator` and `chirp-tweet-separator-indent` settings from your configuration.

- Rename `chirp-home` to `chirp`. Update any key bindings that call the old name.
- Remove the website metadata scraper and its options `chirp-link-card-prefetch-enabled`, `chirp-link-card-prefetch-concurrency`, and `chirp-link-card-fetch-timeout`. A positive `chirp-link-card-max-per-tweet` enables the single card supplied by X.

### Added

- Show a blue verification badge beside account names by default, with a compact `✪` in text mode. Set `chirp-show-premium-badges` to nil to hide it.
- Add the author or @mention at point to an owned X list with `a`, and edit a list’s name, description, or visibility with `e`.
- Automatically translate visible posts and quotes into the configured target language when `chirp-auto-translate-except` specifies which languages to keep in the original.
- Browse account activity with `M-x chirp-notifications` (`i`), with distinct faces per event type, timestamps, and `N` pagination, plus optional desktop notifications (`chirp-notifications-mode`).
- Search X directly with `/` (with minibuffer history) and press `TAB` in search buffers to toggle between `Top` and `Latest`.
- Direct single-key bindings (`l`, `R`, `B`, `c`, `r`, `Q`, `T`, `y`, `i`) in Chirp browsing views, immediate local updates with rollback on failure for like/repost/bookmark toggles, and active-entry header highlighting (`chirp-highlight-current-entry`).
- Copy opened photos to the system clipboard with `c` or `w` in media views (AppKit on macOS, `wl-copy` on Wayland, `xclip` on X11).
- Mouse-1 click support on tweet metrics (reply, repost, like, quote, bookmark), handles (including `retweeted by` and `replying to`), hashtags, quote headings, links, media, and profile tabs, while clicking ordinary post text places point.
- Compact local timestamps, article headings and links, inline article expansion, and a visual margin for quoted posts.
- Weighted character count, header-line shortcut hints, shaded reply/quote context cards, on-demand attachment previews, discard confirmation on non-empty drafts, native macOS AppKit clipboard paste, and asynchronous `@handle` completion while composing.
- Inline tweet translation (`T` or `x T`).
- Load older entries automatically when scrolling near the bottom of timelines, bookmarks, searches, lists, profiles, threads, notifications, and follower lists. Customize `chirp-auto-load-distance` or use `N` for manual paging.
- Open X, Twitter, and supported shared links with `M-x chirp-open-url` or an optional URL handler in Emacs or Telega, even before opening Chirp. Links from other buffers open in a separate window and keep the source visible.
- Open a reply at point in its thread, with earlier posts above it and subsequent replies below. The reply chain uses timeline spacing and parent links throughout. A control after the visible posts reveals any filtered replies.
- Gapless row-sliced thumbnails for photos, video/GIF covers, and external link previews, including previews inside quoted posts.
- Toggle the author’s X block with `k` or `x k`, including inside a quoted post.
- Add local content filters with `S` or `x S`. Capture starts empty on ordinary text and suggests selected text or a link domain. Use `x F` to edit built-in reply filters and personal mutes as text. Saving reapplies the rules to loaded posts and persists only local changes to the defaults. The editor links to the keyword submission form. Personal rules apply to Home, Following, Search, List, and thread replies. Likes and Bookmarks bypass them. Rules match phrases, link domains, combinations, and regular expressions across posts, quoted posts, and author bios. Existing `@handle` rules remain local.
- Normalize zero-width characters and fullwidth text when matching spam. Built-in reply filters exempt the thread author, your own posts, and accounts you follow. Expand hidden replies to see which rule matched.

### Fixed

- Discard cached and pending reads when the active X account changes through the environment. Keep post actions and quoted-post details scoped to the requesting account, and start desktop notifications from the new account’s first poll.
- Honor the requested page size on cached profile and thread reads. Refreshing a profile also clears older pages in its follower and following lists. Cancel pending background redraws when a view is rendered again.
- Give each Timeline menu destination its own per-account buffer. Switching between loaded views with the menu or between For You and Following with `TAB` restores the existing buffer and reading position.
- Keep the cursor out of post and notification margins, including quoted cards and media slices. Keep avatar and overflow badge widths consistent with their reserved space when Emacs scales images.
- Omit duplicate translations when X misidentifies the original language. Automatic translations also respect the source language reported by the translation service.

- Cap inline media strips at 540 pixels by default (`chirp-media-strip-max-width`). Keep whole thumbnails at their rendered size and put overflow behind `+N`. Update overflowing rows before Emacs displays the narrower window so the badge stays beside the photos during resizing. Width changes that fit the same thumbnails reuse their slices.
- Align post text, media, quoted cards, and action buttons with the author’s name across timelines, threads, and reply notifications. Reserve the avatar column only when avatars are shown.
- Display X articles with their native cover, title, and excerpt in timeline and quoted cards. Open the article from the card. Its own trailing link and inline body illustrations no longer clutter the preview.

- Preserve split timelines while composing a post, reply, or quote. Sending or cancelling closes the temporary draft window and restores any view borrowed by a display rule. Use `x v` to open the confirmed post. Allow image-only posts and validate the long-post limit before uploading.
- Remove confirmed deletions from open views and embedded quotes, including after a For You refresh. Check ownership before deleting. Disable reposts and quotes on protected posts and replies when X restricts the reply action.
- Show pending follow requests and allow cancellation. Sync the confirmed relationship across open views. In Bookmarks, remove the listed post even when point is in a quote or X omits the bookmark flag.
- Use X’s profile Replies timeline and its pagination. Switch between All, Verified, and Mentions in Notifications with `TAB`. Remove an account from an owned list using `C-u a`.
- Cancelling a list picker, list edit, or sign-in prompt after a browser session expires returns control to Emacs cleanly.
- Land on the first new visible For You post after refresh and preserve the reading position when recommendations repeat. Check each distinct post against mute rules once per refresh and continue scrolling from the refreshed cursor, including past pages that repeat previously loaded muted posts.

- Show lists you created or follow in the list picker. Membership alone belongs to X’s separate “Lists you’re on” view.

- After switching accounts, refresh an old view before acting on its posts or authors. Refresh starts at the new account’s first page.
- Continue automatic profile pagination when posts finish loading before account details. Preserve search terms containing literal semicolons when opening shared links.
- Speed up navigation in long timelines and parent lookup in long reply chains. Media redraws keep the current loading status and skip repeated prefetches for existing posts.
- Sign all X API requests (GraphQL reads/writes, REST endpoints including follow/unfollow, and media uploads) with `X-Client-Transaction-Id`, failing closed on writes and falling back cleanly on reads.
- Show tweet actions below the post without underlines and view counts in the header. Separate profile `Posts`/`Joined` from clickable `Following`/`Followers`.
- Keep external links in their original paragraphs. On posts without attached media, show the website card and thumbnail supplied by X. The card replaces its matching trailing link and shows the destination domain beneath a bold title in the normal text color.
- Show the post’s own media before its quoted post. Links and media inside the quote follow the same display rules as the main post.
- Continue sign-in to clipboard or masked paste after all browser profiles fail verification. Verify the environment-selected account when configured. Ignore stale login and cached-read callbacks across session changes, restart quoted-post lookups, and establish a fresh desktop notification baseline.
- Keep drafts tied to the session that opened them and stop publication if the session changes during attachment upload.
- Load older posts after a refresh brings the first posts into an empty Home or Following timeline.
- Keep other views of the same post up to date when one view fails to process a shared response.
- Display replies, mentions, and quotes in Notifications as timeline posts with the same action buttons, counts, and media. Display notification dates in local time and skip non-notification timeline items.
- Show who replied to whom and consistently omit automatic recipient mentions from reply bodies in Notifications, timelines, and threads. Group notifications display the avatars supplied by X in a single row that fits the window. Group activity and reply cards share a left margin in graphical and terminal Emacs. Avatar rows fit split windows, and linked activity supports opening the post in a browser.
- Decrypt supported Chromium cookies inside Emacs so the key stays out of subprocess arguments.
- Recognize a confirmed post ID when X also reports an optional field error, preserving the successful outcome for posts, replies, and quotes.
- Retain excess activity notifications for the next page and fit oversized media previews inside narrow windows.
- Show the quota and retry headers X supplies with posting restrictions and rate-limit errors.
- Update the X operation used to publish standard posts, replies, and quotes to match the current web client.
- Keep pagination on the selected search ordering while switching between Top and Latest.
- Keep pending likes, reposts, and bookmarks consistent across open views. Restore their displayed state together if X rejects the action.
- Preserve reply links across page boundaries and use the explicit parent post ID when available.
- Copy photos with the clipboard tool for the active Linux display session and release entry highlights on redraw.
- Omit tweet separators inside adjacent reply chains (including sibling replies) so dividers appear only between independent posts.
- Render multi-media thumbnails at a uniform row height with rounded borders, horizontal gaps, and a single-row `+N` overflow badge when more items exist than fit in the window (press `RET` and `n`/`p` to browse all items).
- Restore timeline avatars for authors whose name and profile image are supplied separately by X.
- Open a fresh timeline buffer when signing in with a different X account.
- Preserve full NoteTweet text, focus tweets in deep threads, related-post labels, and follow relationships from X's native responses.
- Continue searches, likes, lists, and follower lists past page one; skip duplicate-only feed pages and keep the selected window when appending older entries.
- Open the `M-x chirp-list` picker only while its requesting window and buffer remain active and the minibuffer is free.
- Reopen a failed home timeline by retrying the request instead of reusing the broken buffer, and preserve the current view when a refresh fails.
- Keep usable partial data from X responses and time out stalled requests.
- Open playable video variants, validate image size before reading, and check target file size for symlinked attachments.
- Retain unshown entries from oversized timeline pages locally so pagination and Home/Following refreshes keep working when X reorders the feed.
- Append new entries in Home, Following, and Bookmarks without redrawing earlier pages or repeating media prefetch.
- Retain the failed draft and its attachments while keeping another open draft in place, report whether X rejected a write or the outcome is unknown, and never auto-retry publishing.
- In the Likes timeline and profile Likes tab, `l` and `x l` remove the like from the listed post, including when point is over a quote. The row disappears after X confirms and stays if the request fails.
- Expand default reply spam rules to catch additional affiliate, dating, and drug-spam nickname patterns.

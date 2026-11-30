# chirp.el

It's called Chirp, in loving memory of the name Twitter.

`chirp.el` is an Emacs client for X/Twitter. It fetches data directly from X and renders timelines, threads, profiles, notifications, and media in dedicated `special-mode` and `image-mode` buffers, with editable compose buffers for posting.

## Quick Start

Chirp requires GNU Emacs 29.1 or newer with built-in libxml HTML support. GUI Emacs and `emacs -nw` use the same login flow.

Load Chirp and run `M-x chirp` to open the For You timeline.

```elisp
(add-to-list 'load-path "~/chirp")
(require 'chirp)
```

On first use, Chirp checks local browser profiles, starting with running browsers and the system default. It supports Firefox, Zen, LibreWolf, Dia, Arc, Chrome, Brave, Edge, Chromium, and Vivaldi on macOS and Linux. Browser import uses Emacs SQLite support. Encrypted Chromium cookies also require GnuTLS AES-128-CBC in Emacs and the system keychain where applicable.

If no profile provides a working session, the same login offers clipboard import or masked paste. On a desktop, either accepts a copied X request as cURL or its Cookie header containing the session cookies. Over SSH, paste into the terminal when the remote Emacs cannot see the desktop clipboard. Use `C-u M-x chirp-login` to choose a source explicitly, or `chirp-x-cookie-browser` to set a preferred browser.

Chirp saves a verified import to `~/.emacs.d/chirp/auth.json` with mode `0600`. Set `chirp-x-auth-file` to change the path or run `M-x chirp-logout` to remove the file. Credentials take precedence in this order: the environment pair `TWITTER_AUTH_TOKEN` and `TWITTER_CT0`, the saved file, then `auth-source` (host `x.com`, users `auth_token` and `ct0`). When the environment supplies the account, `M-x chirp-login` verifies it without saving a copy. Unset both variables to select a different account.

Set `chirp-x-query-id-overrides` if X rotates a GraphQL query ID.

## Entry Points

```elisp
M-x chirp
M-x chirp-login
M-x chirp-logout
M-x chirp-notifications
M-x chirp-following
M-x chirp-bookmarks
M-x chirp-likes
M-x chirp-me
M-x chirp-list      ;; choose a list you created or follow
M-x chirp-search
M-x chirp-thread
M-x chirp-open-url
M-x chirp-profile
M-x chirp-profile-followers
M-x chirp-profile-following-users
```

If you switch away while `M-x chirp-list` is loading, run it again to pick from the cached lists.

Use `M-x chirp-open-url` to open a post, profile, list, or search from a copied X link. Twitter and common shared-link domains such as `fxtwitter.com` and `fixupx.com` also work. With Chirp installed as a package, you can register its URL handler before opening Chirp. Other links use your usual browser, and `o` in Chirp still opens the current item in that browser.

```elisp
(with-eval-after-load 'browse-url
  (add-to-list 'browse-url-handlers '(chirp-url-target . chirp-open-url)))
```

## Keys

Use `x h` to switch between For You, Following and your pinned timelines. Use `x s` to add a topic, list or community from the timelines X currently offers. Adding a timeline updates your X account. Use `M-x chirp-list` to browse a list without pinning it.

The timeline pickers provide native completion group headings for Home, List, Topic, and Community. Completion interfaces that support grouping, such as Vertico, show these headings and preserve X account order within each group.

Profile headers and follower/following user cards align their details with the author name beside the avatar, including wrapped descriptions. The avatar gutter is display-only, so the cursor starts at the text. Hiding avatars removes the gutter; profile tabs remain separate from the header.

Like notifications show an avatar-sized heart with the liking users' avatars to its right. Terminal Emacs uses a text heart and user handles; hiding avatars also shows handles. These handles open the users' profiles. Terminal posts keep image/video descriptions and media actions as text entries, without pixel-based image grids or avatar spacing.

Each Timeline menu destination has its own buffer for the current account. For You, Following, Me, Bookmarks and Liked keep their reading position and loaded pages when you switch away. Lists are identified by list ID, searches by query and ordering, and notifications by tab. Selecting an open view returns to it immediately. Press `g` to refresh it. Refreshing a profile or its follower and following lists clears that profile’s cached pages.

Scrolling near the bottom of a paginated view loads older entries and keeps your reading position. The timeline’s mode line shows the loading status even as avatars and previews appear. The default threshold is 160 characters from the end of the buffer. Set `chirp-auto-load-distance` to `0` to wait for the very bottom or to `nil` for manual paging with `N`. When a timeline page contains only previously loaded posts, including muted posts, Chirp tries the next cursor, fetching at most three pages per load. After switching accounts, press `g` in an old view before acting on a post or author.

- `g`: refresh the current view. For You uses the full batch X returned, keeps its recommendation order, and scrolls to the first newly added visible post. When every recommendation is already loaded or hidden, your reading position stays put. Following merges new posts at the top.
- `TAB`: choose a home or pinned timeline, toggle between `Top` and `Latest` in search buffers, cycle notification tabs (`All`, `Verified`, `Mentions`), or cycle profile tabs (`Posts`, `Replies`, `Highlights`, `Media`, `Likes`).
- `n` / `p`: move to the next or previous entry; at the end of a paginated view, `n` loads the next page.
- `N`: load older entries in timelines, searches, lists, profiles, threads, notifications, and follower lists (also retries a failed page load).
- `q`: leave the current view. Menu buffers stay available when you return.
- `RET`: open the item at point (a tweet's thread, a profile, a large media view, a link, or an X article card).
- `/`: search X (with minibuffer history; press `TAB` in search results to toggle `Top` and `Latest`).
- `l` / `R` / `B`: toggle like, repost, or bookmark on the tweet at point; open views preview the new count and revert together if the request fails.
- In Likes (including your profile’s Likes tab), `l` removes the listed post from Likes. In Bookmarks, `B` removes the listed bookmark. Both commands target the listed post even when point is inside its quote. The row disappears when X confirms.
- `c` / `r` / `Q`: compose a new post, reply to the tweet at point, or quote it. Chirp disables reposting and quoting protected posts and replying when X marks the reply action as restricted.
- `a` adds the author or @mention at point to one of your X lists. `C-u a` removes that account from the list you choose.
- `x +` follows, unfollows, or cancels a pending follow request for the author at point. Protected accounts show `Requested` while approval is pending.
- `x d` deletes your own post after confirmation. On success, Chirp removes it from open views, including embedded quotes.
- `e` or `x e`: edit the current list’s name, description, and visibility. From another view, choose a list you own. Cancel any list prompt with `C-g` to leave the list unchanged.
- `T`: translate the tweet at point and display the translation underneath.
- `y`: copy the tweet URL.
- `i`: open Notifications.
- `m`: open the first media item on the current tweet.
- `D`: download the media at point, or pick one item from the current tweet (originals for photos, highest-quality variant for videos).
- `A`: open the author's profile.
- `k` or `x k`: toggle the author’s X block. The menu shows Block or Unblock when the relationship is known.
- `S` or `x S`: add a local content rule. Selected text or a link domain at point prefills the prompt. On ordinary text the prompt starts empty. Use `x F` to edit reply filters and content mutes together.
- `x`: open the transient actions menu.
- `o`: open the current item in a browser.
- Mouse: clicking post text (including quoted text) places point; clicking handles, hashtags, quote headings, links, thumbnails, profile tabs, or tweet action metrics activates that target.

Drafts open in a temporary window below your timelines. Sending or cancelling returns the window to its previous layout and reading position, including when a display rule reuses an existing window.

Inside the compose buffer:

- `C-c C-a`: attach an image file (up to 4).
- `C-c C-v`: paste an image from the clipboard (uses `pngpaste` or built-in macOS AppKit on macOS, `wl-paste` on Wayland, or `xclip` on X11).
- `C-c C-d`: remove an attached image.
- `M-TAB`: complete `@handle` mentions via your active completion frontend (with built-in completion, press `M-TAB` again if the first lookup is still loading).
- `C-c C-c` sends the draft in the background and returns to browsing. Posts, replies, and quotes keep your place in the source view. Press `x v` to open the post X just confirmed. If sending fails, Chirp keeps the draft and attachments. When another draft is open, it stays in its window. Use `C-x b` and the buffer name in the error message to return to the failed draft. Use `C-c C-o` to open your profile and check before retrying.
- `C-c C-k`: cancel the draft (asks for confirmation when you have entered text or attached images).

You can send an image with an empty text body. Chirp submits drafts over 280 weighted characters as long posts, subject to your account’s X permissions, and checks the 25,000-character limit before upload. A draft opened while signed in belongs to that X session. If you switch sessions before posting, Chirp keeps the draft and its attachments. Open a new draft to post from the new session.

## Notifications

Press `i` or run `M-x chirp-notifications` to open Notifications. Press `TAB` to switch between X’s All, Verified, and Mentions feeds. Refreshing or loading older entries uses the selected tab. Replies, mentions, and quotes use the same post layout as the timeline, including media, quoted posts, and the reply, repost, like, quote, and bookmark buttons. Use `n` and `p` to move between notifications. Press `RET` on a reply to open its thread with point on that reply. Earlier posts returned by X appear above it, oldest first, and subsequent replies appear below it. The thread uses the timeline’s reply indentation. When X identifies automatic recipients, they appear in the reply context and the body keeps mentions written by the author. Press `RET` on a `↳ replying to … above` line to jump to the parent post.

Replies show the recipient on a separate line below the author. In graphical Emacs, the author has a clickable avatar. Likes and other group notifications show the avatars X supplied, in order, up to the width of the window. Press `RET` or `A` on an avatar to open that profile. On a linked activity, `o` opens the post in your browser. The notification text gives the total when X includes it. When several windows show the same buffer, the avatar row fits the narrowest window.

To enable periodic desktop notifications:

```elisp
(chirp-notifications-mode 1)
```

The first check after enabling notifications or switching accounts records existing activity silently. Later checks notify once for each new event and run every five minutes by default (freedesktop notifications over D-Bus on Linux, AppleScript on macOS).

```elisp
(setq chirp-notifications-interval 300
      chirp-notifications-max-results 20)
```

## Translation

Press `T` to translate the post at point into `chirp-translation-language` (default `"zh"`). To translate posts automatically as they appear in the window, list the source languages you read in the original:

```elisp
(setq chirp-translation-language "zh"
      chirp-auto-translate-except '("zh" "en"))
```

This keeps Chinese and English posts in the original and displays a Chinese translation under other posts with an identified language. A base code such as `"en"` includes `"en-GB"`. The target language is always exempt. If X mislabels a post, Chirp also checks the source language returned by the translation service and hides results identical to the original. Set `chirp-auto-translate-except` to `nil` (the default) for manual translation only.

## Spam & Mute Filtering

Chirp filters spam replies in thread views and applies your personal mute rules across Home, Following, Search, List, and Thread views. Built-in spam defaults apply only to thread replies and automatically exempt the focus tweet, the thread author's own replies, `Related tweet` entries, your own posts, and accounts you follow. Matching inspects text, author bio, display name, handle, expanded links, and quoted tweets after stripping zero-width characters and normalizing whitespace and fullwidth ASCII.

Threads display the reply chain continuously. When a rule hides replies, use `Show N filtered replies` after the visible posts to reveal them and their matched rules. Press `RET` or click the same control to collapse them again.

Press `S` on a post to add a content mute. Capture starts empty on ordinary text or suggests the selected text or link domain. Press `x F` to open the rules in an editable Emacs buffer. Under **Reply filters**, edit the defaults or add your own reply-only patterns. Under **Content mutes**, edit patterns for Home, Following, Search, List, and thread replies. Move a line between sections to change its scope. Likes and Bookmarks always bypass local filters. To block an account on X, press `k` on its post or profile. Existing local `@handle` rules still work.

Use normal text editing, search, replace, and undo. Save with `C-x C-s` to apply the changes to loaded timelines and threads in place. If the editor already has unsaved changes, `S` appends to that draft. Follow the **Suggest keywords online** link in the editor to open the project's public submission form.

The file `~/.emacs.d/chirp/spam-rules.txt` stores personal mutes and only the local changes to reply defaults. Existing one-rule-per-line files work directly. Editing or deleting a default is remembered across updates, and newly shipped defaults appear automatically. Comments start with `#`; leading `# chirp-reply+` and `# chirp-reply-` lines in the file record reply overrides. Supported rules include:

- `phrase`: case-insensitive literal substring
- `host:t.me`: link hostname filter (matches exact host and subdomains)
- `phrase1 && phrase2`: combined rule requiring every fragment
- `/regexp/`: regular expression match

You can change the file location via `chirp-thread-spam-rules-file`.

```elisp
(setq chirp-thread-spam-keywords nil) ; Disable filtering.

;; Or customize rules in Elisp (nested lists require all fragments to match):
(setq chirp-thread-spam-keywords
      '("联系我领取"
        ("体制内幼师" "sao的很")
        "check my bio asappp"
        "t.me/"))
```

After changing the Lisp option or editing the file externally, refresh a view with `g` and revert an open rules editor with `M-x revert-buffer`. To contribute patterns to the built-in list in [`lisp/chirp-spam-rules.el`](lisp/chirp-spam-rules.el), use the [spam rule submission form](https://github.com/LuciusChen/chirp/issues/new?template=spam-rule.yml).

## Appearance

Post text, media, and actions line up with the author’s name. The left indent is display-only, so moving up or down lands on content, including on wrapped lines and image slices. Tweet actions appear below the post without underlines and highlight on mouseover. Likes, reposts, and bookmarks use distinct colors when active.

A blank line separates posts in timelines, threads, and notifications. To disable highlighting on the active entry's header line:

```elisp
(setq chirp-highlight-current-entry nil)
```

Avatars and media thumbnails can be toggled independently:

```elisp
(setq chirp-show-avatars nil
      chirp-show-tweet-media nil)
```

When thumbnails are hidden, Chirp shows compact text placeholders (including alt text when available) so media keys still work.

## Media

- Links appear where the author placed them. Press `RET` or click a link to open its full destination. Attached media and quoted posts take the place of their short links.
- Photo and video/GIF thumbnails keep their dimensions in a single row up to `chirp-media-strip-max-width` pixels wide (540 by default), including gaps and the overflow badge. As you resize the window, Chirp updates the row as soon as the number of whole thumbnails that fit changes. The narrowest window showing the buffer determines the available width. Press `RET` on `+N` to open the first hidden item, then use `n` or `p` to browse the gallery. If no thumbnail fits, the badge opens the first item.
- X article cards show the publisher’s cover above the title and excerpt. Click the card or press `RET` to read the article. The full text expands in place when available. Preview-only and quoted cards open the article in its thread. Body illustrations load when you read the full text.
- Posts with attached photos, videos, or GIFs show the media. For other posts Chirp displays the website card supplied by X, if any. Card images scroll by text row. Press `RET` or click the card to open its page. Set `chirp-link-card-max-per-tweet` to 0 to show only inline links.
- List views display cached avatars and thumbnails immediately and prefetch missing ones in the background (video/GIF covers use upstream previews or `ffmpeg` when available).
- Press `RET` on a thumbnail to open a photo in `image-mode`, or play a video through `mpv` (falling back to the browser when `mpv` is unavailable).
- Inside the media viewer, press `n` / `p` to switch items, `c` or `w` to copy the current photo to the clipboard, `D` to download, `o` to open in a browser, and `q` to close.

Common media and cache options:

```elisp
(setq chirp-video-player-window-size '(1280 . 720)
      chirp-media-download-directory "~/Downloads/chirp/"
      chirp-backend-read-cache-ttl 15)
```

Point `chirp-video-player-command` at another player or set it to `nil` to always open videos in a browser. Set `chirp-media-render-from-cache-only` to `nil` to fetch thumbnails synchronously, or `chirp-media-prefetch-images` to `nil` to disable background prefetching.

## Notes

- X can change its web API without notice. Reading bookmarks works, while creating a bookmark currently returns HTTP 404.

## Acknowledgments

Chirp’s native X web API backend, including transaction signing and the GraphQL and REST adapters, was adapted from the [`emacs-apps/chirp` fork](https://github.com/emacs-apps/chirp).

## License

Chirp is available under the [MIT License](LICENSE).

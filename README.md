# chirp.el

[![MELPA](https://melpa.org/packages/chirp-badge.svg)](https://melpa.org/#/chirp)

> It's called Chirp, in loving memory of the name Twitter.

Chirp is an Emacs client for X/Twitter. Read timelines side by side, follow a thread, or write a post from an Emacs buffer. Chirp talks directly to X's web API and works in both graphical and terminal Emacs. For reading Twitter through Gnus, see [nntwitter](https://github.com/dickmao/nntwitter).

![For You and Following timelines side by side in Emacs](screenshots/timeline.png)

## Quick start

Requires GNU Emacs 29.1+ with libxml and Transient 0.7.0+. With Emacs 30 or later, you can install Chirp from GitHub:

```elisp
(use-package chirp
  :vc (:url "https://github.com/LuciusChen/chirp" :rev :newest))
```

For a manual checkout at `~/chirp`, add this to your init file:

```elisp
(add-to-list 'load-path "~/chirp")
(require 'chirp)
```

On Windows, [sign in from the clipboard](#sign-in) on first use. On macOS and Linux, run `M-x chirp` to import your browser session and open For You.

## Sign-in

**Windows.** Use the browser where you normally sign in to X.

1. Sign in to X, open Developer Tools (`F12`), select **Network**, and reload your timeline.
2. Right-click a signed-in request to `x.com` and copy it as cURL. Depending on the browser, the menu item may say **Copy as cURL** or **Copy as cURL (cmd)**. You can also copy the request's `Cookie` header.
3. In Emacs, run `M-x chirp-login` and confirm the clipboard import. Once Chirp verifies and saves the session, you can close the browser.

**macOS and Linux.** Automatic browser import supports Firefox, Zen, Chrome, Chromium, Brave, Edge, and Vivaldi. On macOS it also supports Arc and Dia, and on Linux, LibreWolf. Chirp prioritizes running browsers and the system default. Use `C-u M-x chirp-login` to choose the source yourself, or set `chirp-x-cookie-browser` to prefer one browser.

Automatic import needs Emacs SQLite support. Encrypted Chromium cookies also need GnuTLS AES-128-CBC and access to the system keychain where applicable.

Other browsers can also supply a request copied as cURL or its `Cookie` header. If the clipboard is unavailable, paste it at Chirp's masked prompt, which also works over SSH.

Chirp checks credentials in this order:

1. The environment variables `TWITTER_AUTH_TOKEN` and `TWITTER_CT0`. Unset both to switch away from that account.
2. `chirp-x-auth-file`, normally `auth.json` under `chirp-cache-directory`. Chirp sets file mode `0600` on macOS and Linux. `M-x chirp-logout` removes this file.
3. `auth-source` entries for host `x.com` with users `auth_token` and `ct0`.

## Commands

Run these with `M-x`. Press `x` or `?` in a Chirp view for the actions menu.

| Command | What it opens or does |
| --- | --- |
| `chirp` / `chirp-following` | Open For You or Following. |
| `chirp-switch-timeline` | Choose For You, Following, or a pinned timeline in the minibuffer. |
| `chirp-add-timeline` | Pin a topic, list, or community to your X account. |
| `chirp-list` | Browse a list you own or follow. Open Members or Followers from the heading or the `x` menu. In Members, use `RET` for the profile, `x d` to remove someone from your own list, and `q` to return. |
| `chirp-search` / `chirp-thread` | Search X, or open a thread by post ID or URL. |
| `chirp-open-url` | Open a supported X URL (post, profile, list, search, home, bookmarks, or notifications). |
| `chirp-bookmarks` / `chirp-likes` | Open your bookmarks or likes. |
| `chirp-me` / `chirp-profile` | Open your own profile or look up someone else. |
| `chirp-profile-followers` / `chirp-profile-following-users` | See who follows an account or whom it follows. |
| `chirp-notifications` | Read your account activity. |
| `chirp-login` / `chirp-logout` | Verify an X session or remove the session saved by Chirp. |

### Opening links from other buffers

To open `x.com`, `twitter.com`, and proxy links (`fixupx.com`, `fxtwitter.com`, `vxtwitter.com`, `fixvx.com`, `twittpr.com`) from Telega, Org, or another `browse-url` caller, register Chirp as a handler:

```elisp
(with-eval-after-load 'browse-url
  (add-to-list 'browse-url-handlers '(chirp-url-target . chirp-open-url)))
```

Chirp opens the link in a separate window. If Emacs cannot split a window, Chirp reports the buffer name so you can open it with `C-x b`. Press `q` to dismiss the view or `o` to open the item in your browser. Other URLs use your usual browser.

## Keybindings

### Browsing

| Key | Action |
| --- | --- |
| `n` / `p` | Move to the next or previous entry. At the end, `n` loads the next page. |
| `N` / `g` | Load an older page or retry it / refresh the current view. |
| `RET` | Open the item at point. On a reply target, jump to the parent post or open its thread if the post is outside the timeline. |
| `TAB` | Expand or collapse **Show more** or filtered replies at point; otherwise cycle thread, profile, notification, or Top/Latest search tabs. |
| `S-TAB` | Cycle thread, profile, notification, or Top/Latest search tabs even when point is on a long post. In threads and profiles, point follows the selected tab. |
| `x h` / `x g a` | Switch timelines / pin a timeline. |
| `x g m` / `x @` | Browse a list you own or follow / open a profile by handle. |
| `x g e` | Choose one of your lists and open its management menu. |
| `/` / `i` | Search X with minibuffer history / open notifications. |
| `q` | Leave the view. Timeline menu buffers keep their position and loaded pages for the current account. |
| `c` / `r` / `Q` | Compose a post, reply, or quote (split into a thread with `C-c /`). |
| `l` / `R` / `B` | Toggle like, repost, or bookmark. Removing the current post from Likes or Bookmarks moves point to the next post, or the previous one at the end. |
| `t` | Translate the post or profile bio at point inline. |
| `a` / `f` | Open the author's profile / follow, unfollow, or cancel a follow request. |
| `m` / `D` | Open the first media item / download the item at point or choose one from the post. |
| `y` / `C-u y` / `o` | Copy the post URL / copy the link under point (including website cards) / open in browser. |
| `x +` / `x C-u +` | Add or remove the author or @mention at point from one of your lists. |
| `x k` / `x d` | Block or unblock the author / delete your own post (both ask for confirmation). |
| `x z` | Mute or unmute the author on X. |
| `x s m` / `x s f` | Add a personal mute rule / edit reply filters and mutes. |
| `x` or `?` | Show the same menu of views and actions. Common actions such as `r` (reply) also work directly in the buffer. |

Open timelines keep their position and loaded pages. Press `g` for fresh posts. Paging starts within `chirp-auto-load-distance` characters of the end (`160` by default). Use `0` to wait for the bottom or `nil` for manual paging with `N`.

Opening another post or reply reuses the same thread buffer for your account. If you opened the thread from a timeline, `q` returns you to your place there. Recommendations appear under **Related tweets**, after the conversation and its replies.

![Thread view with inline keyboard photos, activity tabs, and an indented reply](screenshots/thread.png)

Profiles show **Posts**, **Replies**, **Highlights**, and **Media** tabs (plus **Likes** on your own profile). The follow button sits beside `@username`. Press `RET` or click the handle to open the profile in your browser, or a count to open its account list.

Opening a post shows its full text and translation. Long posts in feeds and replies start as previews. Press `TAB` anywhere on the post (or click **Show more** / press `RET` on it) to expand or collapse the full text and its translation inline. Quoted posts expand independently. Thread tabs show Replies (`x g r`) with related posts, Quote Tweets (`x g q`), or Retweets (`x g t`).

Reposts show the repost icon before `retweeted by @handle`. Clicking ordinary post text places point, while handles, hashtags, quote headings, links, thumbnails, profile tabs, and action counts are clickable. To change the color of links in post text, customize `chirp-link-face`.

In graphical Emacs, press `SPC` on an author or @handle to preview that account. Moving the mouse over the same name also opens the preview.

After two idle seconds in a focused For You, Following, topic, list, or community timeline, Chirp can fetch the first page for your next `g`. Posts appear when you refresh. Set `chirp-timeline-prefetch-interval` to the minimum interval in seconds (default 180), or to `nil` to disable prefetching.

### Composing

Drafts open below your timeline. When you reply to a reply, the draft shows its author and the account they replied to. When you quote a reply, the preview shows who the quoted post was replying to. Sending or cancelling restores the previous window layout. Pasting or attaching media inserts it at the cursor. Keep typing after it, or press Backspace to remove it. Drafts over 280 weighted characters are sent as long posts, up to 25,000 characters if your X account allows them.

Use `C-x 0` to put a draft aside. Press `c` to resume your account's post draft, or `r` / `Q` on the same post for a reply or quote. Text, attachments, and point stay where you left them.

Any draft (`c`, `r`, or `Q`) can become a thread. Press `C-c /` to split a post over 280 characters at natural breaks (keeping existing attachments with the first part), cut a shorter post at point, or start a new post at the end. Each post has its own text and attachments, and the mode line shows its position and character count. Delete a divider (such as `C-k` on it) to join two posts. Publish the full thread with `C-c C-c`. Empty sections are skipped. If sending fails partway through, the draft keeps the unconfirmed posts for retry, and `x v` opens the thread from its first post.

![Two-post thread draft below the original post, with an attached photo and the second post’s character count](screenshots/compose.png)

| Key | Action |
| --- | --- |
| `C-c /` | Split a long post to fit, split a shorter post at point, or start the next post in a thread. |
| `C-c C-a` | Attach a JPEG (including progressive JPEG), PNG, GIF, WebP, BMP, TIFF, MP4, MOV, WebM, or MPEG-TS file with `chirp-compose-attach-media` (up to four attachments per post). Delete an attachment like text. |
| `C-c C-v` | Use `chirp-compose-paste-media` to paste a clipboard image, video data on macOS, or a media file copied in Finder, Explorer, or a Linux file manager. On Wayland this uses `wl-paste`, and on X11 it uses `xclip`. |
| `M-TAB` (also `TAB` with `tab-always-indent` set to `complete`) | After `@` and two characters, match visible authors first and search X by name or handle, including accounts you don’t follow. Each row shows the account’s display name. Select a row to insert its `@handle`. X results are cached for five minutes across drafts. |
| `C-c C-l` | On an `@handle`, choose a post by that account, newest first. The list shows short excerpts. Toggle the highlighted post’s full text with `C-c C-p`. Selecting a post replaces the mention with its URL. |
| `C-c C-c` | Send in the background. For videos, the mode line shows progress. Search `*Messages*` for `Chirp video` to see stage timings. From a Chirp view, `x v` opens the confirmed post. |
| `C-c C-o` | Open your profile to check whether a post appeared before retrying. |
| `C-c C-k` | Cancel the draft. Chirp asks before discarding text or attachments. |

If sending fails, Chirp keeps the draft and its attachments. Use `C-x b` and the buffer name in the error message to return to it.

## Notifications

Press `i` to read activity and `TAB` to switch between All, Verified, and Mentions. Each notification uses the timeline’s entry separator. Likes, reposts, and follows show an icon beside the actors’ avatars, with the message and time below. The thumbnail shows the post’s first attachment. Quoted posts show their text and links. Click the thumbnail or press `RET` on notification text to open the post. Press `m` on the thumbnail to open the media. To receive desktop alerts, enable polling:

```elisp
(chirp-notifications-mode 1)
```

The mode line shows the Twitter bird followed by X’s unread notification count (`Chirp` when nerd-icons is unavailable). It hides the indicator at zero. Click the count or press `i` in Chirp to open **All** and mark the displayed activity as read. Chirp checks the count every 60 seconds by default (`chirp-notifications-interval`). Starting with the first check, Chirp announces activity marked unread by X via D-Bus on Linux, AppleScript on macOS, or the echo area on Windows. `chirp-notifications-max-results` limits the desktop alerts to the newest 20 entries per check by default.

## Translation

Press `t` for a manual translation. To translate visible posts into Chinese while keeping Chinese and English in the original, use:

```elisp
(setopt chirp-translation-language "zh"
        chirp-auto-translate-except '("zh" "en"))
```

A base language code covers its regional variants, so `"en"` also covers `"en-GB"`. Chirp skips the target language and posts with no identified language. By default, the target is `"zh"` and `chirp-auto-translate-except` is `nil` (manual translation only).

## Reply filters and content mutes

Built-in rules hide spam replies in threads while exempting the focus post, the thread author's replies, related posts, your own posts, and accounts you follow; use **Show N filtered replies** to inspect what matched. Personal mutes apply to Home, Following, Search, List, and thread replies, whereas Likes and Bookmarks always show everything.

Press `x s m` on a post to add a mute (selected text or a link domain prefills the prompt), or press `x s f` to edit **Reply filters** and **Content mutes** together and save with `C-x C-s`.

| Rule | Matches |
| --- | --- |
| `phrase` | A case-insensitive substring. |
| `host:t.me` | Links to that host or its subdomains. |
| `phrase1 && phrase2` | Both fragments. |
| `/regexp/` | An Emacs regular expression. |
| `@handle` | Legacy/Lisp-only author handle match. |

`chirp-thread-spam-rules-file` defaults to `spam-rules.txt` under `chirp-cache-directory`. It stores personal mutes and your edits to the built-in reply rules. You can also set `chirp-thread-spam-keywords` in Lisp, for example `'("check my bio" ("offer" "DM me"))`. A nested list requires every fragment. Set the option to `nil` to disable both filters and mutes. After an external edit, refresh the view with `g` or use `M-x revert-buffer` in the rules editor.

To suggest a new built-in rule, see the [default patterns](chirp-spam-rules.el) and the [submission form](https://github.com/LuciusChen/chirp/issues/new?template=spam-rule.yml).

## Appearance and media

Graphical Emacs shows avatars, inline media, X articles, and website cards. Media thumbnails share a single row and adjust their slices when you change the buffer's text size. Each video shows its duration in the lower-left corner when X supplies it. Press `RET` on `+N` to open the first item that didn't fit. In `emacs -nw`, media entries show text and any available alt text. The same opening and download keys work there.

Press `RET` on a photo to open it in `image-mode`, on a video to play it with `mpv` or in your browser, or on an X article card to read the full article in post details. Clicking the card also opens those details. In the media viewer, `n` / `p` switches items (including across videos), `c` or `w` copies the photo, `v` plays a video, `D` downloads, `o` opens the browser, and `q` closes the viewer.

Expanded X Articles preserve headings, emphasis, links, lists, Markdown code blocks, and tables. Tables reflow when you resize the window or zoom text, switching to labeled rows if columns no longer fit side by side.

| Option | Default | Controls |
| --- | --- | --- |
| `chirp-hide-promoted-posts` | `t` | Hide promoted posts from timelines. |
| `chirp-highlight-current-entry` | `t` | Highlight the current entry's header. |
| `chirp-show-entry-separators` | `t` | Draw a separator line between posts in graphical frames. |
| `chirp-link-face` | `(link font-lock-constant-face)` | Face for links and inline expansion controls. |
| `chirp-show-premium-badges` | `t` | Show a blue verification badge beside the account name (`✪` in text mode). |
| `chirp-show-avatars` / `chirp-show-tweet-media` | `t` / `t` | Show avatars and media thumbnails independently. |
| `chirp-media-strip-max-width` | `540` | Maximum width of a thumbnail row in pixels. |
| `chirp-cache-directory` | `~/.emacs.d/chirp/` | Stores the saved session, filter rules, clipboard attachments, and media cache. To relocate them, move the directory and set this option to its new path. |
| `chirp-media-cache-max-bytes` | `268435456` | Maximum media disk cache size (256 MiB) before oldest files are pruned (`nil` disables pruning). |
| `chirp-link-card-max-per-tweet` | `1` | Set to `0` to show only inline links for websites. |
| `chirp-video-player-command` / `chirp-video-player-window-size` | `mpv` if found / `nil` | Choose the player (`nil` opens the browser) and initial mpv size, e.g. `'(1280 . 720)`. |
| `chirp-media-download-directory` | `~/Downloads/` | Where to save downloaded files. |
| `chirp-media-render-from-cache-only` / `chirp-media-prefetch-images` | `t` / `t` | Show cached images immediately and fetch missing previews in the background. Chirp groups downloads so curl can reuse connections. |
| `chirp-backend-read-cache-ttl` | `15` | Seconds to cache thread, profile, and article reads. Set to zero to disable read caching, including account searches. |

Run `M-x customize-group RET chirp` to see all options and faces. Run `M-x chirp-media-prune-cache` to trim the media cache manually, or `M-x chirp-backend-clear-cache` to drop cached reads.

## X API notes

Chirp disables `url-automatic-caching` for authenticated X requests while still allowing Emacs’s HTTP cache to reuse the public X transaction script on `304 Not Modified`, so you do not need to turn off `url-automatic-caching`.

If adding a bookmark returns HTTP 404, open the post on X to bookmark it; reading bookmarks still works in Chirp. If X rotates a GraphQL query ID, feature flag, or field toggle, override them with `chirp-x-query-id-overrides`, `chirp-x-feature-overrides`, and `chirp-x-field-toggle-overrides`.

## Acknowledgments

Chirp's transaction signing and GraphQL and REST adapters were adapted from the [emacs-apps/chirp fork](https://github.com/emacs-apps/chirp).

## License

[MIT](LICENSE)

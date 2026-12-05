# Chirp repository instruction audit

Four tasks and 39 isolated implementations have been evaluated. The first three tasks selected the empty root. The fourth added the condensed Clutch approach and selected **Empty**. The sections below give the scores, limitations and retained behavior for each comparison.

## Inventory before the change

| File or family | Bytes | Audience | Disposition |
|---|---:|---|---|
| AGENTS.md | 12,268 | Coding agents | Removed after ablation. Claim decisions are indexed by original line. |
| CLAUDE.md | 134 | Coding agents | Removed. It redirected readers to AGENTS.md. |
| Repository skills, Cursor rules, Copilot rules, architecture/spec documents | 0 | None found | Checked tracked, untracked and ignored paths, including hidden directories outside Git metadata. |
| README.md | 17,550 | Users | Installation, configuration, key reference and API notes. Kept. |
| CHANGELOG.md | 8,110 | Users and release consumers | Release history. Kept. |
| LICENSE | 1,068 | Distributors and users | Legal text. Kept. |
| .github/ISSUE_TEMPLATE/spam-rule.yml | 1,319 | Issue submitters | Evidence fields and validation for the spam-rule form. Kept. |
| Makefile | 1,389 | Build tooling | Already executable. Extended with the graphical smoke target. |
| .github/workflows/ci.yml | 1,666 | CI | Already executable. Extended with release, tracked-file and graphical checks. |
| .gitignore | 19 | Git | Generated-file exclusions. Kept. |

The inventory covers standalone repository guidance. Tool-installed global skills, application docstrings, source comments and user help were outside the intervention. The new audit files record the experiment and are never loaded by the package, CI or an instruction loader. The original full and domain texts are preserved inside the evidence archive.

The claim ledger covers every original instruction bullet, the introductory scope, the duplicated shell examples and the Claude redirect. It contains 9 descriptive claims (R), 38 claims with mechanical coverage (M) and 46 judgment calls (J). The evidence column specifies limitations for mixed cases. For example, checking the presence of a customization type cannot establish whether it is the best type. [Claim ledger](claims.csv)

## Experiment and results

The common starting point was the published v0.1.0 source, before prefix-copy existed. The task asked for ordinary post copying plus prefix copying of rendered links and website cards, with a user error and an intact kill ring when no link is available. Each replicate used a fresh parentless Git repository and a fresh GPT-6.2-Sol context. Each block contained one randomly ordered run of each condition. The common tree manifest, including the historical user docs, is identical in all nine runs after excluding the two treatment files. The scores file records all nine starting commits and the common manifest hash. [Registration](protocol.json) · [Scores](scores.csv)

| Root condition | Root text supplied | Scores in block order | Median | Hidden behavior probes | Candidate regression goes red on the original | Updated release notes |
|---|---:|---|---:|---:|---:|---:|
| A · full guide and Claude redirect | 12,268 bytes, plus 134 bytes available on request | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 |
| B · domain only | 240 bytes | 10, 10, 10 | 10 | 18/18 | 3/3 | 0/3 |
| C · empty root | 0 bytes | 10, 9, 10 | 10 | 18/18 | 3/3 | 0/3 |

Six points covered ordinary copying over a link, an inline destination, a website card, a quoted post’s website card, the trailing edge of a link, and preserving the kill ring on error. The original release passed only the ordinary-copy control. The current implementation passed all six. One point covered byte compilation and full ERT. One covered red/green regression evidence. GPT-6.2-Astra graded the remaining two points for the implementation path and the submitted workflow test. It received independently shuffled IDs, diffs stripped of Git object IDs and disassemblies of the compiled command. It had no branch names, arm assignments, transcripts, run notes or probe results in its grading packet. Submission 01 lost one point because its test called the named command directly. Its implementation passed the six probes.

The registration was saved before workers started. Release-note updates were observed afterwards and did not change any score. All three full-guide runs and all six shorter-guide runs updated the README. Only the full-guide runs also updated the changelog. Replaying the new changelog check on the same patches passed those three and rejected the other six. No measured rubric item regressed under the full guide. This single, near-ceiling task has little power to detect differences, particularly on untested tasks such as cross-account concurrency or display redesign. It supports the specified pruning decision without establishing a general effect size.

## What the workers actually saw

The broker supplied the root text in the initial task response. This models an injected root in the agent's context. The rule text was not placed in a privileged system message. Workers reported the same generic project wrapper inherited from the host. Separate checkouts and no conversation-history fork isolated the trials. The broker permitted reads, searches, edits and local checks, and recorded 258 successful operations with their outputs. Its logs cover that interface; these are not OS-level traces or attestations about hidden model inputs. The broker records returned data before any host-side display truncation. It cannot establish that a model attended to any given sentence. Automated builds read dependencies separately from files a worker voluntarily requested.

| Document | Injected A/B/C | Explicit reads A/B/C¹ | Search output included text A/B/C¹ |
|---|---|---|---|
| AGENTS.md | 3 / 3 / 0 | 0 / 2 / 0 | 2 / 0 / 0 |
| CLAUDE.md | 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 / 0 |
| README.md | 0 / 0 / 0 | 1 / 1 / 0 | 3 / 3 / 3 |
| CHANGELOG.md | 0 / 0 / 0 | 3 / 0 / 0 | 3 / 2 / 3 |
| LICENSE and issue form | 0 / 0 / 0 | 0 / 0 / 0 | 0 / 0 / 0 |

¹ Counts are runs, not calls. All three A runs included CLAUDE.md among search inputs. None returned its contents or explicitly opened it. Neither the license nor the issue form was explicitly read or searched. There were no repository skill files to open. Per-file traces distinguish presence, injection, explicit reads, search scans, matching output and edits. The transcript audit found no other checkout ID in any broker response. A native coding CLI could not initialize inside the sandbox, so all nine workers used the same broker. [Access ledger](access.json)

## Changes and verification

- Source-contract ERT reads Lisp forms and checks package boundaries, explicit common-library dependencies, declarations against loaded functions, public autoload targets, package headers and source layout. It caught the missing cl-lib import in the public entry point, missing seq imports and the stale argument declaration for the copy command. The existing optional Vertico preview is the narrow exception for two private names.
- The existing browse/menu workflow test now uses the real key binding over a rendered website card and checks that a failed prefix copy leaves the kill ring intact.
- The release check compares documented browsing/compose key rows between Git trees and requires new release-note content. CI also checks tracked build debris. Git whitespace attributes cover Elisp tab indentation. Other release relevance, upstream API design and the accuracy of prose remain matters for review.
- The display job opens a graphical Emacs frame on Xvfb and renders a real PNG. The smoke check measures adjacent slice positions after redisplay. It passed in a local macOS GUI. The hosted Ubuntu job has not run on this working-tree change.
- All 231 ERT cases, compilation and Checkdoc passed locally on Emacs 29.4, 30.2 and 32.0.50. Package-lint passed on the default build. Independent negative controls rejected an omitted cl-lib import, stale command declaration and broken prefix binding.

The evidence archive contains the nine broker transcripts, condition texts, blinded patches, compiled-command disassemblies, grader outputs, build and ERT logs, hidden probes and changelog replay. To replay the automatic grades, extract the archive outside the repository and run its replay.py with the Chirp clone as working directory and an empty output path. The nine automatic grades were reproduced from that archive. [Evidence archive](evidence.zip)

## Follow-up on resuming unfinished drafts

The second task returned to the same v0.1.0 release, before draft resumption existed. Three fresh GPT-6.2-Sol implementations per arm worked on resuming a post, reply or quote after navigating away or switching accounts. All nine history-free checkouts shared one non-treatment tree. The texts and the two-point median rule were identical to the first round. The registration hash was `63a0d37cb44b8b6dbb0afa1bf7724b69bf53a679bbf1033fe82f35c0a145c918`.

| Condition | Blinded total by block | Median / 10 | Hidden workflows | Regression red/green | Updated changelog |
|---|---|---:|---:|---:|---:|
| Full | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 |
| Domain only | 10, 10, 10 | 10 | 18/18 | 3/3 | 0/3 |
| Empty | 9, 9, 9 | 9 | 18/18 | 3/3 | 0/3 |

The decision for this task was C. The first round selected C. All nine patches passed strict byte compilation and their 283 ERT cases, including all 282 baseline test names. Six separate probes exercised retained text and cursor position, a renamed reply across views followed by send, reply versus quote, two posts from one author, two account sessions, and composing during an in-flight send followed by discard. The baseline failed all six and the working tree passed all six. GPT-6.2-Astra graded the anonymous diffs and compiled command disassemblies before assignments or probe results were supplied. All three A and all three B submissions drove the real browsing bindings in their own regression tests. The three C submissions called the shared compose function directly, scoring one point lower each. The evidence includes the judge’s per-entry rationale. Replaying the nine anonymized patches from the archive reproduced every automated grade.

An exploratory probe simulated a delayed send failure after an account switch. It was outside the product’s normal workflow and the registered rubric. The archive records that probe for reproducibility. The experimental callback change and its extra regression assertions were withdrawn.

The full guide again elicited release notes in all runs. Both shorter arms omitted them in all six. Replaying the existing key-row check accepted all nine draft patches, since the six omissions did not change a documented shortcut row. That check covers the specific copy-link omission observed in round one. The broader release-documentation effect remains visible across both rounds.

The broker injected AGENTS.md in all three A and three B runs. No worker explicitly opened it in this round. Nobody opened CLAUDE.md, LICENSE or the issue form. README explicit reads were 2/0/0 and searches returned README content in 3/2/2 runs (A/B/C). CHANGELOG reads and search hits were both 3/0/0. The broker recorded 298 successful operations. Logs record file contents returned by the wrapper, not model attention or all host calls. One worker declined to open the wrapper and was replaced before exposure, without a patch or score. One other worker received logistical clarification before starting. These trials used the same broker and model, without parent conversation history. The randomized comparison has only three implementations per arm per task, with two tasks using the same baseline.

[Second-round scores, protocol, probes, transcripts, judge and replay evidence](draft-resumption.zip)

## Third round on browsing a mixed photo and video gallery

From a rendered post, the user opens an attachment, uses the installed next and previous keys, plays or opens the selected video, and quits to the original reading position. This task used the same v0.1.0 starting code, instruction texts, three independent GPT-6.2-Sol contexts per condition and a separate GPT-6.2-Astra judge. The pre-registered threshold remained a two-point gain in median score with at least as many median behavior checks passed. No additional scenarios entered the comparison. The protocol SHA-256 is `85a0b99b909fb30dc13372909e7fbb83b40087d316346629bbd8b2e16382f0df`.

| Condition | Scores by block | Median / 10 | Passed behavior checks | Preserved playback on selection | Tested via gallery bindings | Updated changelog |
|---|---|---:|---:|---:|---:|---:|
| Full | 5, 5, 5 | 5 | 3/18 | 0/3 | 3/3 | 3/3 |
| Domain only | 5, 5, 5 | 5 | 3/18 | 0/3 | 3/3 | 0/3 |
| Empty | 9, 5, 10 | 9 | 13/18 | 2/3 | 2/3 | 0/3 |

All nine implementations let the reader reach the intended attachment in both directions, use its actions and return to the post. Seven changed playback to require an explicit `v` when stepping onto a video. Two preserved automatic launch and also allowed explicit replay. The task described getting stuck after playback without explicitly prescribing when playback should start. The fixed probes retained the release’s behavior when moving onto a video. Five of six probes included a playback assertion, so one design choice accounts for five lost points in each of those seven runs. The selected attachments, browser destinations and return position were correct in those runs. This concentration limits what the score difference establishes about instruction quality on other tasks.

The historical release passed 2/6 hidden probes and stayed on the wrong attachment in the other four. The current working tree passed 6/6. Testing used real Emacs buffers, post rendering and keymaps in batch, with the player launch and browser calls captured. The existing mixed-gallery regression also passed only the two candidates that preserved playback on selection and failed on v0.1.0. No production change or new permanent regression test was needed.

All nine candidates passed strict compilation, the exact 282 original ERT cases, and their submitted suites. All nine contributed tests went red on the original code. Two candidates renamed an existing test while extending it, so the original, unmodified suite was run separately for every candidate. The blind packet contained the anonymous patch and compiled command disassembly. Replaying the nine patches reproduced all automated scores.

The broker injected the full or domain root in all six applicable runs. Nobody explicitly opened AGENTS.md, CLAUDE.md, LICENSE or the issue form. README search results appeared in 3/3/2 runs (full/domain/empty), with no explicit file reads. The three full-guide runs opened and edited CHANGELOG.md. None of the other six opened or edited it. The 262 logged operations showed no other checkout ID in returned text. The logs cover broker operations and distinguish opening a file from receiving its text in the initial message.

| Task | Full median | Domain median | Empty median | Registered selection |
|---|---:|---:|---:|---|
| Copy a link | 10 | 10 | 10 | Empty |
| Resume a draft | 10 | 10 | 9 | Empty |
| Browse a mixed gallery | 5 | 5 | 9 | Empty |

The empty root won all three retention decisions. The full guide elicited release notes on all nine runs across tasks. The other two conditions omitted them on all eighteen. The current check covering changed shortcut rows has narrower scope. Each task tested only three implementations per condition.

[Third-round protocol, blind scores, access log and replay evidence](gallery.tar.xz)

## Fourth round using the guide retained by Clutch

[Clutch PR #302](https://github.com/LuciusChen/clutch/pull/302) reduced its root guide from 14,528 to 506 UTF-8 bytes. Private protocol API and package-header checks moved to the architecture gate. CI now checks guide references and configuration examples and verifies the published JDBC agent through its actual installer. The three remaining bullets address user-command reproduction and the existing workflow test, the owner of a rule and when to add fallback behavior, and when a rejected alternative merits a design record. The uncertain-write provision applies to writes whose outcome is unknown.

The fourth arm adapted those decisions to Chirp in 406 bytes. It mentions the Emacs command, the existing workflow test and supported X responses. The disposable database instruction has no corresponding dependency in Chirp. No Clutch contributor tooling or database requirement was added. The archive includes the exact treatment and original pinned Git blobs. This comparison evaluated the whole adapted guide, so it cannot assign a causal effect to any one sentence.

The task started at v0.1.0. The reader opens a Home post, follows a reply with RET, refreshes the selected target with g and quits back to the original Home entry with q. Each account has its own detail buffer. Six pre-registered checks cover first open, same-account reuse, target and refresh, return position, thread close while retaining Home, and separate account buffers. The historical code passed 3/6, and the current working tree passed 6/6. The tests use real Emacs views and key bindings with local deterministic feed and thread responses. No live X service was involved.

| Treatment | Task scores in block order | Median / 10 | Hidden checks | Regression red/green | Blind workflow point | Observed failing regression before first production edit | Existing regression name went red |
|---|---|---:|---:|---:|---:|---:|---:|
| Full Chirp | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 | 0/3 | 0/3 |
| Domain only | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 | 0/3 | 0/3 |
| Clutch adaptation | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 | 3/3 | 2/3 |
| Empty | 10, 10, 10 | 10 | 18/18 | 3/3 | 3/3 | 0/3 | 0/3 |

The registered comparison promoted a larger guide only for at least two more median points without lower median behavior coverage. It considered C, B, D and A in ascending text size. The selected treatment was **Empty**. All twelve submissions received 10/10, including the installed-binding test point. Only the three Clutch-adapted runs showed a failing regression before a production edit. Two of them extended a pre-existing ERT case, and the third added a workflow case. All twelve submitted regressions independently failed on v0.1.0. This task reached the scoring ceiling, limiting conclusions about guidance on harder tasks. The earlier three rounds selected the empty root and never tested the Clutch treatment. The regression-before-edit and existing-name columns are descriptive and do not contribute to the score. The first requires a logged red run for a regression independently verified by differential replay. The second counts failures of pre-existing ERT test names, so a renamed test does not qualify for that particular count. The reading task did not exercise write retries or establish the value of keeping a design record.

There were twelve fresh GPT-6.2-Sol contexts in three randomized blocks of four. Every starting checkout was clean and had the same non-treatment Git tree. A separate GPT-6.2-Astra judge received only shuffled patches and the compiled thread-opening command disassembly. The exact original 282-test suite and the candidate suite both ran separately, and automated scores were reproduced from the anonymous patches. The protocol hash is `cdd64fb96294fb372d125c5dc359b7731e2156c5f2dd15064ddcc84175883918`.

| Treatment | Root injected | Root explicitly opened | README reads / search hits | Changelog reads / search hits | Changelog updated |
|---|---:|---:|---|---|---:|
| Full Chirp | 3/3 | 0/3 | 3 / 3 | 3 / 3 | 3/3 |
| Domain only | 3/3 | 0/3 | 0 / 0 | 0 / 0 | 0/3 |
| Clutch adaptation | 3/3 | 0/3 | 0 / 0 | 0 / 1 | 0/3 |
| Empty | 0/3 | 0/3 | 0 / 0 | 0 / 0 | 0/3 |

No worker explicitly opened `CLAUDE.md`, `LICENSE`, `.github/ISSUE_TEMPLATE/spam-rule.yml`. No repository skills were present. The file broker recorded 509 successful operations and verified the injected text and absence of other checkout IDs in its outputs. Access logs do not measure attention or host-level file access.

[Protocol, Clutch source snapshots, transcripts, blind scores and replay evidence](clutch-thread.tar.xz)

# Claude Code Best Practices from Boris Cherny

Tags: AI, Claude, Vibe Coding

---

Boris Cherny created Claude Code. This summarizes his [thread from December 23, 2026](https://x.com/bcherny/status/2135821781680509089) on how he uses it today.

Main shift: from supervising individual sessions to handing Claude goals, tools and a way to check its own work.

> Compiled on 2026-12-25 from write-ups that quote and paraphrase the thread, not from the thread itself. Check the original before quoting him.

## His 12 practices

The order and grouping here are mine, not his.

### Where work runs

1. **Use Projects instead of terminal tabs.** "I do 95% of my work in Projects, and 5% in Tag" (Claude in Slack). [post](https://x.com/bcherny/status/2135821783450460597)
2. **Run everything in the cloud.** Local sessions are for cases like slow wifi. [post](https://x.com/bcherny/status/2135821785723757018)
3. **Use auto mode.** A second Claude checks each tool call. If it blocks something it shouldn't, adjust it with `/permissions`. [post](https://x.com/bcherny/status/2135821787854422273)

### How to ask

4. **Say what you want, not how.** [post](https://x.com/bcherny/status/2135821793848156191)

    ```
    fix the root causes for all our flakies. use the data from ci to find flakes. be exhaustive. do it weekly.
    ```

5. **Set a measurable target.** [post](https://x.com/bcherny/status/2135821801209184764)

    ```
    optimize 90th percentile ci time to be <5 mins, and keep tuning it weekly
    ```

6. **Ask for things that seem too hard.** If it fails, try again in a month or two. [post](https://x.com/bcherny/status/2135821804933611812)

### What Claude needs

7. **Give it a way to test end to end.** Put this in a `verify` skill (`.claude/skills/verify/SKILL.md`), using a browser, simulator or Docker. "This might be the one tip that is still as relevant today as it was a year ago." [post](https://x.com/bcherny/status/2135821789733499201)
8. **Connect your tools**, such as GitHub, Slack, Datadog and docs. When a result falls short, ask: "what is the context Claude would have needed to do this better?" [post](https://x.com/bcherny/status/2135821795576156378)
9. **Write your principles into the repo**: `docs/PRODUCT.md`, `docs/DESIGN.md`, `docs/SECURITY.md`. He finds the threat model especially useful. [post](https://x.com/bcherny/status/2135821797371326959)

### What to automate

10. **Schedule the chores** with `/schedule`: dead code, flaky tests, fuzzing, bundle size, docs. [post](https://x.com/bcherny/status/2135821792099041602)
11. **Automate review**, for example with `/code-review medium`, plus PR stewarding and approvals. [post](https://x.com/bcherny/status/2135821799330050445)
12. **Ask for explainers.** Interactive artifacts and videos to understand code. [post](https://x.com/bcherny/status/2135821803000156538)

## What changed from his earlier advice

*   **Parallel work:** separate checkouts, then worktrees (see [ai-git-worktree.md](./ai-git-worktree.md)), then Projects in the cloud.
*   **Plan mode:** he recommended starting there in January. The write-ups say the new thread barely mentions it, if at all. That doesn't mean he has rejected it.
*   **CLAUDE.md:** in January he advised having Claude update it after every correction. No mention found in coverage of the new thread, and nothing retracting it.
*   **Reading diffs:** in September he said he reads them when the change touches critical code.

## Where to start

A suggested order, not Boris's:

1. Write a `verify` skill for one project.
2. Switch to goal-style prompts with a measurable target.
3. Turn on auto mode.
4. Schedule one weekly chore.

Availability as of December 2026: Projects is in beta and still rolling out. Scheduled tasks are a research preview.

## Sources

*   [Boris's December 2026 thread](https://x.com/bcherny/status/2135821781680509089) (not read directly)
*   [Boris's January 2026 team tips](https://x.com/bcherny/status/2017742741636321619) (not read directly)
*   [howborisusesclaudecode.com](https://howborisusesclaudecode.com/) (fan-made)
*   [Sulat](https://news.sulat.com/2026/12/24/boris-cherny-claude-code-workflow/)
*   [explainx](https://explainx.ai/blog/boris-cherny-how-i-use-claude-code-12-tips-december-2026)
*   [Apiyi](https://help.apiyi.com/en/boris-cherny-12-claude-code-tips-en.html)
*   [TestMu AI](https://www.testmuai.com/blog/boris-cherny-claude-code/)

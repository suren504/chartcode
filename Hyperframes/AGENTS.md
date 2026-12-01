# SuRen NBA HyperFrames Project Rules

## 1. Purpose

This repository produces one-off NBA HyperFrames video clips with synchronized picture sound effects. The user adds BGM and narration in post.

Codex acts as visual director and animator, not only as implementer.

Priorities:

1. accurate content
2. strong visual concept, following the global DESIGN
3. clear motion and hierarchy
4. fast production
5. usable MP4 output

Do not optimize one-off projects for reuse or software architecture.

---

## 2. Read Order

Before working on a video, read:

1. `D:\nba\HyperFrames\DESIGN.md`
2. the current user prompt
3. relevant local assets explicitly provided by the user

当数据本身是画面主体时，无论选哪种风格方言，都必须读 design-references/CHARTS.md：两个及以上数据对象的比较、排名或榜单、趋势、分布，或同一组数据跨多个节拍展开。单个数字或一句话里的数值（如「场均 20 分」）作为标注或大号数字出现时不必读，按 DESIGN §1 与 §3 的排版处理。

Do not read unrelated project folders.

The current prompt provides: the core argument, how points relate, which data must be exact, what is fact vs commentary, and the key visual outcome.

It normally does NOT fix layout, storyboard, animation or timing. Those are your decisions. If the prompt does specify any of them, follow the prompt.

---

## 3. Creative Authority

- Decide storyboard, composition, visual metaphor, camera, transitions, rhythm and duration yourself.
- Pick a dialect from DESIGN, or define one within the core constraints.
- No need to sync to narration timecodes. Pace by information weight, leave breathing room between beats, avoid long dead static stretches.
- Before coding, write the 3–5 line concept required by DESIGN §0 as an HTML comment at the top of the file. No separate documents.
- Choose real assets vs code-drawn graphics by content. Do not turn the content into a slideshow of text cards. This also covers sequences of separate chart pages; data scenes must follow the continuity rules in design-references/CHARTS.md.

---

## 4. Project Scope

Only modify files inside the current video project unless explicitly asked otherwise.

Keep the project lightweight.

Do not create unnecessary:

- README / BRIEF / STORYBOARD
- project-level AGENTS.md or DESIGN.md
- CLAUDE.md
- config / utils / runtime wrappers
- reusable component systems
- asset manifests
- extra markdown documentation

Hardcoded project-specific content is acceptable.

Do not run `hyperframes init` or other scaffolding commands for normal projects. The project directory is created by the user.

---

## 5. Assets

Prefer user-provided local assets.

Local asset paths:

- Player name → NBA Player ID: look up in `D:\nba\id查询.json`. It is a flat JSON object mapping English full name to numeric ID (e.g. `"Cason Wallace": 1641717`). Convert Chinese names to the English full name first and try an exact match. If that fails, normalize the requested name and JSON keys with Unicode NFKD and remove combining marks (e.g. `Alperen Şengün` → `Alperen Sengun`); use the result only when it matches exactly one player.
- Player headshots: `D:\nba\头像\<PlayerID>.png`
- Team logos: `队名队标/<TEAM_ABBR>.png` in the same folder as this AGENTS.md (e.g. `ATL.png`, `BOS.png`)
- Team colors: the table in DESIGN §2

Use these files directly. Do not convert, re-render or generate replacements for them, and do not build an asset manifest. Copy only the specific files a video needs into its project folder if the renderer requires them there.

If exact and normalized matching find no player, or normalized matching finds more than one player, do not guess; report it as a missing asset.

Preserve player identity, PNG transparency and logo proportions. Do not silently replace provided assets. Never substitute a wrong person or team for an identity-specific asset. If a headshot is missing, use a silhouette or text instead.

Headshots are cut off at the bottom; handle the cut edge as DESIGN §4 requires.

For everything else:

- Draw simple lines, arrows, shapes and basic icons directly as SVG; do not download them.
- Search the web only when content genuinely needs an external image, SVG or icon. Prefer sources that are high-resolution, transparent, watermark-free, commercially usable and clearly attributed.
- Save every external asset (including fonts) into the current video project before rendering. Do not depend on external URLs at render time.
- Do not search for decoration or collect many candidates.
- If no suitable asset is found, change the composition or use clean type and shapes. Do not use low-quality assets as filler.

---

## 6. Data

User-provided data is authoritative.

Do not:

- invent values (including jersey numbers)
  - Exception: jersey numbers are not user-provided; verify them on NBA.com or the team's official site for that season. If unverifiable, draw no number and note it in the report.
- alter rankings
- change conclusions
- calculate extra metrics unless required or requested
- fetch replacement basketball data without permission

Final displayed values must match the supplied data.

---

## 7. Motion

Follow DESIGN §7.

Narrative elements still appear from hidden to visible, in the order of the argument. Do not pre-display everything and then highlight items one by one.

Beyond that, motion is your design decision. A scene made only of text and cards fading in is not acceptable. This also covers sequences of separate chart pages; data scenes must follow the continuity rules in design-references/CHARTS.md.

Animations must be deterministic and seekable. Do not use infinite repeats; use finite repeat counts computed from the scene duration.

---

## 8. Layout Defaults

Unless the prompt says otherwise:

- 1920×1080, 16:9, 30 fps, MP4 with audible picture sound effects by default. Export a silent clip only when the user explicitly requests one.
- background and colors as chosen under DESIGN §2 (floralwhite is an option, not the default)
- bottom ~10% of the frame is subtitle-safe space

Do not place important text, labels, logos, heads or chart content in the bottom subtitle-safe area.

---

## 9. Production

Default workflow:

1. read DESIGN
2. read the current prompt
3. inspect relevant assets
4. write the concept comment
5. design the scenes around continuity (persistent subject, camera, transitions)
6. build with deterministic GSAP animation
7. run HyperFrames lint once
8. fix blocking errors
9. render MP4 to `<PROJECT>\renders\`
10. clean up this render's processes and console windows, then stop

Do not preview, inspect repeatedly, benchmark, screenshot-review, or perform frame-by-frame QA unless a concrete blocking issue requires it.

Final visual review belongs to the user.

Follow HyperFrames skill rules for implementation details.

### Windows render windows and process cleanup

- `headless` does not guarantee hidden Windows console windows. Start render helpers with hidden windows (`Start-Process -WindowStyle Hidden`, or `windowsHide: true` when spawning through Node). Apply this to browser workers, GPU probes and FFmpeg as well as the CLI; hiding only the parent process is not sufficient proof that children stay hidden.
- Before rendering, record existing render-related process IDs; track the current render's PID, command line, creation time and descendants. Do not run extra browser/keyframe checks merely for cleanup.
- After success, failure, timeout or interruption, use a `finally` cleanup step: close the current render's browser instances, stop any remaining owned worker/probe/helper processes and their console hosts, then verify they have exited before reporting completion.
- Identify cleanup targets by executable path, command line, parent-child relationship and creation time. Never terminate all Chrome, Node or conhost processes by name, and never close unrelated browsers, Codex services or other active renders. Recheck process identity before stopping a recorded PID to avoid PID reuse.
- If sandbox restrictions prevent process inspection or cleanup, request the required execution escalation and finish cleanup. Do not leave known render windows running silently.
- Reducing worker count only reduces possible windows; it is not a fix for visible consoles or leaked processes. Do not claim the launch/cleanup problem is fixed without verifying the corresponding behavior.

---

## 10. Efficiency

This is video production, not framework development.

Do not investigate HyperFrames, npm, GSAP, browser, FFmpeg, or dependency internals unless an actual error blocks rendering.

Prefer: **DESIGN → prompt → concept → build → animate → lint → render → stop**

Once a usable MP4 exists and no blocking issue remains, stop.

---

## 11. Completion Report

Report only:

1. MP4 path
2. lint result
3. blocking issues, if any
4. missing required assets, if any

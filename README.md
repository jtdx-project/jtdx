# JTDX (yanjz124 fork)

A personal fork of [JTDX](https://github.com/jtdx-project/jtdx) with extra passive-mode automation, observability, and integrations. Same GPL-3.0 license; same modes (FT8, FT4, JT65, JT9, T10, WSPR); same authors of all core code (Joe Taylor K1JT, Igor Chernikov UA3DJY, Arvo Järve ES1JA, plus everyone else credited in [THANKS](THANKS)). This fork adds bot-grade passive-mode behavior and a few quality-of-life integrations on top.

> **Upstream:** <https://github.com/jtdx-project/jtdx> — please use upstream for general JTDX support and questions. This fork is not endorsed by the upstream maintainers.

## What's different from upstream

### Passive-mode overhaul
- **Scored candidate ranking** combining JTDX's existing priority (new DXCC, new grid, new prefix, new call, etc.) with: recency of last decode, signal strength, region heatmap from PSK Reporter, observed reply-to-others count, retry fatigue, busy-with-others penalty.
- **Visible candidate list** under the Band Activity pane — table of every station the bot is considering with rank, country, grid, SNR, last-heard, score, and status (CALLING / cooldown / busy / pinned).
- **Manual override** — double-click any row to call that station immediately; right-click for explicit ignore durations (5 min / 10 min / 30 min / 1 h / 4 h / 1 d / session).
- **Iterative selection** — when the top candidate is rejected (cooldown, region, busy, retry fatigue) the next one is evaluated instead of sitting idle.
- **Exponential cooldown with persistence** — repeat-deadbeat stations get longer cooldowns (1.5× per consecutive give-up, capped 30 min) and cooldowns survive JTDX restarts via `cooldowns.json`.
- **Cooldown breakthrough** — a station on cooldown that calls *us* directly is taken off cooldown and switched to as top priority.
- **Region targeting** — Phase-4 filter that demotes basic-priority stations from continents that PSK Reporter says aren't currently hearing us. Sample-size guarded; never blocks new-DXCC/new-call categories.
- **Busy-with-others handling** — pauses retry counter while target is mid-QSO with a different station instead of burning retries.
- **Staleness give-up** — bails on a station early after two of its TX slots pass with no decode (three for stations the current goal is hunting).

### Passive goals
Choose what the unattended bot optimizes for in the menu next to **Passive mode → Passive goal**:

| Goal | Prefers | Calls per station |
|---|---|---|
| Balanced | JTDX highlight priority + behavior (old behavior) | configured count |
| Max QSO rate | loud, recently heard, idle operators with no pileup | count − 1 (min 2) |
| New DXCC | entities never worked, then new on this band | +4 for targets (max 12) |
| New regions | new CQ/ITU zones, grids, then distance | +4 for targets |
| New callsigns | calls never worked on any band | +4 for targets |
| Long-distance DX | great-circle distance (8000 km+ = target) | +4 for targets |

Novelty is looked up in the logbook directly, so goals work whatever highlight options are enabled. Hover a row in the candidate panel to see why it scored the way it did. All goals still skip stations already worked on this band and mode, and avoid stations that are busy or in a pileup.

### FCC guard and unattended safety (US operators)
- **License class** (menu → License class (FCC)): blocks any transmission, TUNE included, whose signal falls outside your RTTY/data privileges (47 CFR 97.301/97.305). For 60 m, the signal must sit inside one of the five channels (97.303(h)). Default is *Not enforced*.
- **Automatic-control rules while passive mode drives TX** (97.221): passive mode never calls CQ, and refuses to transmit on 60 m. On HF outside the 97.221(b) sub-bands it only answers stations (responding to interrogation). On 6 m and up, automatic control is fully allowed.
- **Safety lock**: Halt Tx (button, Alt+H or a remote UDP halt), the FCC guard, a WSPR guard-band hit, and low RF output all lock TX off. Passive mode never re-arms TX while locked; only clicking Enable TX clears the lock.
- **No keying at startup**: passive mode starts locked unless **Resume passive TX at startup** is checked.

The guard does not check power limits (e.g. 200 W PEP on 30 m), and it cannot tell whether the station you answer is itself under local control. Those remain the control operator's responsibility.

### Auto band switching
Menu next to **Passive mode → Auto band switching** (off by default), with **Bands for auto switching** to pick the candidates (80–10 m preselected; 160 m and 6 m available).
- **What it weighs**: the sun's elevation at your grid (day, night, greyline, season), solar flux and Kp fetched from NOAA SWPC every 3 hours, and how many stations JTDX actually decoded on each band during recent visits. Fresh decode counts outweigh the model, so a band that is open beyond expectation wins.
- **When it moves**: checked once a minute after a decode cycle. It stays at least 15 minutes on a band, or leaves after 6 minutes if the band is dead (under 2 decodes per cycle). It switches only when the best band beats the current one by a clear margin, and never while a QSO may be open (TX in the last three cycles).
- **Compliance**: a band is a candidate only if its FT8/FT4 frequency passes the license and automatic-control checks. 60 m is never chosen in passive mode.
- **Tuning**: band changes use the normal *ATU tune on band change* path, with the same rules. With passive mode in control on HF outside the 97.221(b) sub-bands, no tune carrier is sent. The KX2 ATU recalls each band's stored match, so tune each candidate band once by hand.
- Each decision and the reason for it go to ALL.TXT (`Auto band: ...`).

### Elecraft KX2 / KX3 / K3 and unattended rig handling
- **ATU button works with every split mode**: the tune request was dropped when split was set to *Fake It*; it is now forwarded.
- **Correct ATU command per rig**: Elecraft rigs get the documented switch tap directly (KX2 `SWT20;`, KX3 `SWT44;`, K3/K3S `SWT19;`). Hamlib's generic tuner call sends a Kenwood command Elecraft firmware ignores, so it is skipped for these rigs.
- **ATU tune on band change, once per band per session**: the KX2 ATU remembers each band, so it is not retuned on every hop. It is skipped when the tune carrier would fall outside your license privileges, when TX is locked, or when passive mode is in control on HF outside the 97.221(b) sub-bands (an unattended tune carrier answers no one). Tune once by hand on each band before leaving the station.
- **Low-output protection** (needs **Output power** checked in Settings → Radio): JTDX keeps the normal output level per band. If the output stays below half of it for 3 transmissions in a row, it means SWR fold-back or a weak battery: passive mode locks TX, and attended mode shows a warning. The power label shows tenths of a watt below 10 W.
- **Rig link drops no longer stall an unattended station**: in passive mode JTDX retries the CAT connection with backoff (10 s up to 5 min) instead of opening a modal dialog. TX stays off until the rig answers again.
- **Passive-mode preflight**: turning passive mode on turns AutoSeq on and warns about a missing callsign/grid, auto-log, license class, rig connection, and the Output power reading. While TX is locked, the Enable TX tooltip shows why.

### Integrations
- **PSK Reporter self-monitor** — periodic poll of `pskreporter.info` for reception reports of your own callsign. Status box at bottom of main window with TX-success rate (X/N TX heard %), unique RX count, DXCC count, last-spot age, best SNR, continent breakdown. Audible alert if nobody hears you despite recent TX.
- **Wavelog direct upload** — POSTs each logged QSO directly to a Wavelog server. Replaces the need for a separate WaveLogGate process. Reads existing WaveLogGate `config.json` automatically on first run; full UI under Settings → Reporting.

### Observability
- `enableTx_mode()` calls always log to `ALL.TXT` — diagnoses unwanted-TX scenarios without enabling the global debug checkbox.
- PSK Reporter polls write a rolling log (`%APPDATA%\JTDX\psk_self_monitor.log`) plus the latest raw response (`psk_self_monitor_last.xml`).
- Wavelog uploads write to `%APPDATA%\JTDX\wavelog_uploader.log` with call, exit code, server status, response body.
- `jtdx_cli.py` — Python WSJT-X-protocol UDP debug bridge for inspecting state and sending commands from a shell.

### Other fixes
- Right-side "Rx Frequency" window includes any message involving the current DX target, not just messages within ±10 Hz of RX freq.
- Fixed end-of-QSO `m_ntx` reset so passive mode doesn't keep retransmitting the last RR73/73 message.
- Fixed iterator-after-remove crash in the cooldown cleanup path.

## Building from source

Same as upstream JTDX. Tested on Windows 11 with MSYS2 mingw64 toolchain (Qt 5.15, Hamlib 4.x, OpenSSL 3.x):

```bash
mkdir build && cd build
cmake -G "MinGW Makefiles" -DCMAKE_PREFIX_PATH=C:/msys64/mingw64 \
      -DCMAKE_BUILD_TYPE=Release -DWSJT_GENERATE_DOCS=OFF \
      -DCMAKE_INSTALL_PREFIX=C:/JTDX ..
mingw32-make -j8
mingw32-make install
```

For Linux/macOS see the upstream JTDX [README](README) and [INSTALL](INSTALL).

## Releases

Pre-built Windows installers attached to each tagged release. See [Releases](https://github.com/yanjz124/jtdx/releases). CI builds via GitHub Actions on every tag matching `v*`.

## License

GPL-3.0-or-later, same as upstream JTDX. See [COPYING](COPYING).

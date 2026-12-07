---
name: lunchtime
description: Set the user's Slack status to a synonym for "lunch" for an hour via Firefox, then fire an urgent desktop notification when the break ends. Use when the user types /lunchtime or says they're going to lunch.
argument-hint: 'optional: minutes (default 60)'
disable-model-invocation: true
---

# Lunchtime

Minutes come from the args, default 60.

1. Pick a random, fun synonym for "lunch" (e.g. luncheon, nosh, tiffin, grub, chow, midday feast, refuelling, smoko). Vary it each time.
2. Set the Slack status with the `firefox` MCP tools (snapshot before each interaction):
   - Open `https://app.slack.com/client`. If it shows a sign-in page, stop and ask the user to log in in that Firefox window, then continue.
   - Click the "User: …" button in the "Control strip" toolbar → "Update your status" (or "Edit status: …"). The dialog's text input is focused; clear it and `type_text` the synonym.
   - Emoji: click the "Status emoji" button, `type_text` "sandwich" into the picker search, then press Enter. Clicking the result doesn't select it.
   - "Duration" combobox → "1 hour" for 60 minutes, otherwise "Choose a start and end time…". Re-snapshot the listbox and check the option text before clicking.
   - Screenshot to check the emoji, text and duration, click Save, then confirm the user menu shows "Edit status: sandwich emoji…".
   - Snapshot selectors are flaky in Slack; scope with `.ReactModal__Content` or `[role="menu"]`/`[role="listbox"]`.
3. Run `~/.claude/skills/lunchtime/lunchtime.sh <minutes>` to schedule the critical back-to-work notification (a systemd user timer, so it fires even if this session ends).
4. Reply with one line: the status and when lunch ends.

If the `firefox` MCP tools aren't available, stop and give the user this setup command:
`claude mcp add --scope user firefox -- npx -y @mozilla/firefox-mcp@0.11.0 --firefox-path /usr/bin/firefox-developer-edition --profile-path ~/.local/share/firefox-mcp --tool-preset slim`

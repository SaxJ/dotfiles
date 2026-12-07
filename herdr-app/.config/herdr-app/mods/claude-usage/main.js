import { View, div } from "gpui-kit";
import { h_flex } from "gpui-base";
import { theme, home, readTextFile, checking, window } from "herdr";

const POLL_MS = 5 * 60 * 1000;
const URL = "https://api.anthropic.com/api/oauth/usage";

const readToken = async () => {
  const raw = await readTextFile(`${home()}/.claude/.credentials.json`);
  return raw ? JSON.parse(raw)?.claudeAiOauth?.accessToken ?? null : null;
};

const fetchUsage = async () => {
  const token = await readToken();
  if (!token) return { error: "not logged in" };
  const res = await fetch(URL, {
    headers: { Authorization: `Bearer ${token}`, "anthropic-beta": "oauth-2025-04-20" },
  });
  if (res.status === 401) return { error: "token expired" };
  if (!res.ok) return { error: `HTTP ${res.status}` };
  return { data: await res.json() };
};

const until = (iso) => {
  const mins = Math.max(0, Math.round((Date.parse(iso) - Date.now()) / 60000));
  const [d, h, m] = [Math.floor(mins / 1440), Math.floor((mins % 1440) / 60), mins % 60];
  return d ? `${d}d${h}h` : h ? `${h}h${m}m` : `${m}m`;
};

const levelColor = (t, pct) => (pct >= 90 ? t.blocked : pct >= 70 ? t.working : t.done);

const meter = (t, label, win) => {
  const pct = Math.round(win.utilization ?? 0);
  const left = Math.max(0, 100 - pct);
  return h_flex().gap(6).items_center()
    .child(div().text_color(t.dim).child(label))
    .child(div().w(36).h(4).rounded(2).bg(t.border)
      .child(div().h_full().w(36 * Math.min(pct, 100) / 100).rounded(2).bg(levelColor(t, pct))))
    .child(div().text_color(levelColor(t, pct)).child(`${pct}%`))
    .child(div().text_color(t.dim).child(`${left}% left${win.resets_at ? ` · ${until(win.resets_at)}` : ""}`));
};

export default class ClaudeUsage extends View {
  init(_props, cx) {
    this.state = { loading: true };
    if (checking()) return;
    this.refresh(cx);
    cx.timer.every(POLL_MS, (cx) => window()?.visible !== false && this.refresh(cx));
  }

  refresh(cx) {
    cx.spawn(async (cx) => {
      this.state = await fetchUsage().catch((e) => ({ error: String(e?.message ?? e) }));
      cx.notify();
    });
  }

  render() {
    const t = theme();
    const { loading, error, data } = this.state;
    const windows = [["5h", data?.five_hour], ["7d", data?.seven_day]].filter(([, w]) => w);
    return h_flex().id("claude-usage").size_full().px(14).gap(14).items_center().justify_end()
      .bg(t.chrome).border_t(1).border_color(t.border).text_size(11.8).text_color(t.muted)
      .on_click((_e, cx) => this.refresh(cx))
      .child(div().text_color(t.accent).child("✳ Claude"))
      .when(loading, (el) => el.child(div().text_color(t.dim).child("…")))
      .when(Boolean(error), (el) => el.child(div().text_color(t.blocked).child(error)))
      .children(windows.map(([label, w]) => meter(t, label, w)));
  }
}

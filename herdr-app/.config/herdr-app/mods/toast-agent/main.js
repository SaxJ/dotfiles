import { View, div } from "gpui-kit";
import { props, closeOverlay, agents, exec, home, checking } from "herdr";

const findAgent = (p) => {
  const id = p.action?.args?.terminal ?? p.action?.args?.address;
  return agents().find((a) => a.address === id);
};

export default class SystemToast extends View {
  init(_props, cx) {
    const p = props() ?? {};
    if (checking()) return;
    const a = findAgent(p);
    const blocked = a?.status === "blocked" || / needs you$/.test(p.title ?? "");
    const title = a
      ? `${a.space_name} › ${a.tab_name || `tab ${a.tab_index + 1}`} · ${blocked ? "needs you" : "finished"}`
      : p.title ?? "Herdr";
    const body = a ? a.pane_name ?? a.title ?? "" : p.body ?? "";
    cx.spawn(async () => {
      await exec("setsid", ["-f", `${home()}/.local/bin/herdr-notify`, title, body, a?.address ?? "",
        blocked ? "1" : "0", JSON.stringify(p.action ?? null)]).catch(() => null);
      closeOverlay(p.overlay);
    });
  }

  render() {
    return div();
  }
}

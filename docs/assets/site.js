// Small helpers. Every page can be read without them.
(() => {
  const all = (q, at = document) => [...at.querySelectorAll(q)];
  // Opened straight from a folder, a link to a folder has to name its page.
  if (location.protocol === "file:") for (const a of all("a[href]")) { const h = a.getAttribute("href"); if (!/^[a-z]+:|^#/.test(h)) a.setAttribute("href", h.replace(/(^|\/)(#|$)/, "$1index.html$2")); }
  // Wide screens show one question at a time beside the list, and always one of them.
  const ask = document.querySelector(".ask");
  if (ask) {
    const wide = matchMedia("(min-width: 64rem)"), items = all("details", ask);
    const room = () => { ask.style.minHeight = ""; if (!wide.matches) return; const was = items.map(d => d.open); let most = 0; for (const d of items) { d.open = true; most = Math.max(most, d.querySelector(".a").offsetHeight); } items.forEach((d, i) => { d.open = was[i]; }); ask.style.minHeight = most + 8 + "px"; };
    for (const d of items) { d.removeAttribute("name"); d.querySelector("summary").addEventListener("click", e => { if (!wide.matches) return; e.preventDefault(); for (const o of items) o.open = o === d; }); }
    const settle = () => { if (wide.matches) { const first = items.find(d => d.open) || items[0]; for (const o of items) o.open = o === first; } room(); };
    settle(); wide.addEventListener("change", settle); addEventListener("resize", room); document.fonts?.ready.then(room);
  }
  // Filter the list of functions.
  const find = document.querySelector(".find");
  if (find) {
    const rows = all(".fns li"), said = document.querySelector(".found");
    find.addEventListener("input", () => { const w = find.value.toLowerCase().split(/\s+/).filter(Boolean); let n = 0; for (const r of rows) { const hit = w.every(k => r.dataset.text.includes(k)); r.hidden = !hit; n += hit; } for (const g of all(".group")) g.hidden = !g.querySelector("li:not([hidden])"); said.textContent = !w.length ? "" : n === 1 ? "1 function" : n ? n + " functions" : "No function matches. Try another word."; });
  }
  // A button that copies code.
  if (navigator.clipboard) for (const pre of all("div.sourceCode pre, pre.sourceCode, pre.type")) {
    const b = document.createElement("button"); b.type = "button"; b.className = "copy"; b.textContent = "Copy"; const text = pre.textContent.split("\n").filter(l => !l.startsWith("#>")).join("\n").trim() + "\n";
    b.addEventListener("click", async () => { await navigator.clipboard.writeText(text); b.textContent = "Copied"; setTimeout(() => { b.textContent = "Copy"; }, 1500); }); pre.append(b);
  }
})();

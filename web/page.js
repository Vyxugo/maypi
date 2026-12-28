
// Only in the web page: the browser does not ask the page for a download, so the
// file is read first and saved after.
document.addEventListener("click", async e => {
  const a = e.target.closest("#get"); if (!a) return;
  e.preventDefault(); e.stopImmediatePropagation();
  const busy = document.querySelector(".busy"), word = { es: "Preparando el archivo…", pt: "Preparando o arquivo…" }[document.documentElement.lang] || "Preparing the file…", old = busy.textContent;
  busy.textContent = word; busy.classList.add("on", "soft");
  try {
    const r = await fetch(a.href), name = /filename="?([^";]+)/.exec(r.headers.get("content-disposition") || ""); if (!r.ok) throw r.status;
    const url = URL.createObjectURL(await r.blob()), k = document.createElement("a"); k.href = url; k.download = name ? name[1] : "maypi"; document.body.append(k); k.click(); k.remove(); setTimeout(() => URL.revokeObjectURL(url), 60000);
  } catch (x) { console.error("download", x); }
  busy.classList.remove("on", "soft"); busy.textContent = old;
}, true);

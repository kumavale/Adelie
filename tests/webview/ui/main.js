const { invoke, listen } = window.adelie;

// 標準出力の文字コードは、環境によって変わるので、ASCIIだけを使う
const escape = text => text.replace(/[^ -~]/g, c => `\\u${c.charCodeAt().toString(16)}`);
const log = (name, value) => invoke("log", `${name}: ${escape(JSON.stringify(value))}`);
const check = async (name, f) => {
    let value;
    try { value = await f(); } catch (error) { value = error.message; }
    await log(name, value);
};
/** 失敗した理由は、WebView2のバージョンによって変わる */
const fails = (name, f) => check(name, async () => {
    try { await f(); } catch { return "failed"; }
    return "succeeded";
});

await check("size", () => [innerWidth, innerHeight].map(size => Math.round(size)));
await check("style", () => getComputedStyle(document.body).margin);

await check("add", () => invoke("add", { title: "\"<b>\\ペンギン🐧", done: false }));
await check("add", () => invoke("add", { title: "2", done: true }));
await check("divide", () => invoke("divide", { left: 7, right: 2 }));
await check("divide", () => invoke("divide", { left: 7, right: 0 }));
await check("wrong type", () => invoke("divide", { left: "7", right: 2 }));
await check("no arguments", () => invoke("divide"));
await check("exception", () => invoke("throw", 256));
await fails("io error", () => invoke("read", "none/none.txt"));
await check("surrogate", async () => (await invoke("surrogate")).charCodeAt(1));
await check("dialog", () => invoke("dialog"));
await check("unknown", () => invoke("unknown"));
await fails("cyclic", () => { const value = []; value.push(value); return invoke("throw", value); });
await fails("too deep", () => { let value = 1; for (let i = 0; i < 200; i++) value = [value]; return invoke("throw", value); });

// 1つ目の関数が例外を発生させても、2つ目を呼び出す
const numbers = [];
const stop = listen("progress", n => { if (n === 2) stop(); throw new Error("ignored"); });
await new Promise(resolve => {
    listen("progress", n => { numbers.push(n); if (n === 3) resolve(); });
    invoke("start");
});
await log("progress", numbers);

const get = async path => { const response = await fetch(path); return [response.status, response.headers.get("Content-Type"), (await response.text()).trim()]; };
await check("asset", () => get("sub/名前 1.txt?query"));
await check("directory", () => get("/sub/"));
await check("not found", () => get("/../main.ad"));

// 埋め込んだファイルのスクリプトだけを実行し、外部とは通信しない
await check("inline script", () => window.inline ?? "blocked");
await fails("eval", () => (0, eval)("1"));
await fails("fetch", () => fetch("https://example.invalid/"));
await fails("fetch localhost", () => fetch("http://127.0.0.1:1/"));
await check("frame", async () => {
    const frame = document.createElement("iframe");
    frame.src = "/sub/";
    document.body.append(frame);
    await new Promise(resolve => { frame.onload = resolve; });
    return typeof frame.contentWindow.adelie;
});

// `invoke`を使わないものは無視する。他のページには移動しない
window.chrome.webview.postMessage("text");
window.chrome.webview.postMessage({ id: "1", command: "finish" });
window.open("https://example.invalid/");
location.href = "https://example.invalid/";
await new Promise(resolve => setTimeout(resolve, 100));
await log("page", location.href);
await invoke("finish");

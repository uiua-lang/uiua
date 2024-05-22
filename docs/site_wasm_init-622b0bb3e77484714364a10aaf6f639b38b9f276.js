import init from "./site-622b0bb3e77484714364a10aaf6f639b38b9f276.js";
// In worker
if (typeof window === "undefined") {
  const module = await new Promise(resolve => {
    const receiveModule = event => {
      if (!(event.data instanceof WebAssembly.Module)) return;
      self.removeEventListener("message", receiveModule);
      resolve(event.data);
    };
    self.addEventListener("message", receiveModule);
    self.postMessage("uiua:request-wasm-module");
  });
  await init({ module_or_path: module });
} else {
  globalThis.uiuaWasmWorkerUrl = import.meta.url;
  const response = await fetch(new URL("./site_bg-622b0bb3e77484714364a10aaf6f639b38b9f276.wasm", import.meta.url));
  if (!response.ok) {
    throw new Error(`Failed to load WASM module: ${response.status} ${response.statusText}`);
  }
  const module = WebAssembly.compileStreaming
    ? await WebAssembly.compileStreaming(response)
    : await WebAssembly.compile(await response.arrayBuffer());
  globalThis.uiuaWasmModule = module;
  await init({ module_or_path: module });
}

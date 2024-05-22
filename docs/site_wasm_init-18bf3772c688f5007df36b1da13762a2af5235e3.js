import init from "./site-18bf3772c688f5007df36b1da13762a2af5235e3.js";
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
  const response = await fetch(new URL("./site_bg-18bf3772c688f5007df36b1da13762a2af5235e3.wasm", import.meta.url));
  if (!response.ok) {
    throw new Error(`Failed to load WASM module: ${response.status} ${response.statusText}`);
  }
  const module = WebAssembly.compileStreaming
    ? await WebAssembly.compileStreaming(response)
    : await WebAssembly.compile(await response.arrayBuffer());
  globalThis.uiuaWasmModule = module;
  await init({ module_or_path: module });
}

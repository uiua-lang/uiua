import init from "./site-9f9d2ba1e8a94932a434b047eed5d6676de7eca2.js";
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
  const response = await fetch(new URL("./site_bg-9f9d2ba1e8a94932a434b047eed5d6676de7eca2.wasm", import.meta.url));
  if (!response.ok) {
    throw new Error(`Failed to load WASM module: ${response.status} ${response.statusText}`);
  }
  const module = WebAssembly.compileStreaming
    ? await WebAssembly.compileStreaming(response)
    : await WebAssembly.compile(await response.arrayBuffer());
  globalThis.uiuaWasmModule = module;
  await init({ module_or_path: module });
}

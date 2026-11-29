let engine;
self.onmessage = async ({data}) => {
  try {
    const start = performance.now();
    if (data.operation === 'load') {
      engine = await import(data.module);
      const metadata = engine.init ? await engine.init() : null;
      self.postMessage({id: data.id, result: metadata, ms: performance.now() - start});
    } else {
      const result = await engine[data.operation](...data.args);
      self.postMessage({id: data.id, result, ms: performance.now() - start});
    }
  } catch (error) {
    self.postMessage({id: data.id, error: String(error.stack || error)});
  }
};

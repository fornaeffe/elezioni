/** One outstanding task per slot; ordered commit before slot reuse bounds both
 * the reorder queue and durable progress. Also used for resumed ID prefixes. */
export async function runOrderedPool<W extends { close(): void }, R extends { simulation: number }>(
  workers: readonly W[], total: number, cancelled: () => boolean,
  compute: (worker: W, simulation: number) => Promise<R>,
  commit: (simulation: number, worker: W, ready: R) => Promise<void>, completed = 0,
): Promise<void> {
  if (!Number.isSafeInteger(completed) || completed < 0 || !Number.isSafeInteger(total) || total < completed)
    throw new RangeError('Invalid ordered-pool ID range');
  if (total > completed && !workers.length) throw new RangeError('Ordered pool requires a worker');
  const pending = new Map<number, { worker: W; ready: Promise<{ ready: R } | { error: unknown }> }>();
  let dispatched = completed;
  const dispatch = (worker: W) => {
    if (cancelled() || dispatched >= total) return;
    const simulation = ++dispatched;
    const ready = compute(worker, simulation).then(ready => ({ ready }), error => ({ error }));
    pending.set(simulation, { worker, ready });
  };
  try {
    for (const worker of workers) dispatch(worker);
    for (let simulation = completed + 1; pending.has(simulation); simulation++) {
      const slot = pending.get(simulation)!, settled = await slot.ready;
      if ('error' in settled) throw settled.error;
      if (settled.ready.simulation !== simulation) throw new Error('Compute worker returned a different simulation ID');
      await commit(simulation, slot.worker, settled.ready);
      pending.delete(simulation); dispatch(slot.worker);
    }
  } finally { for (const worker of workers) worker.close(); }
}

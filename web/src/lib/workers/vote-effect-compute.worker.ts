import { prepareVoteEffectCompute, type VoteEffectComputePacket } from '../politics/vote-effect/compute';
import { errorDiagnostic } from '../core/operation-error';
import { voteEffectError } from '../politics/vote-effect/contract';

type Request = { type: 'vote-effect-compute'; requestId: number } & (
  { action: 'initialize'; packet: VoteEffectComputePacket } | { action: 'plan'; simulation: number } |
  { action: 'analyze'; simulation: number; increment: number; unavailable: boolean } | { action: 'cancel' });
let prepared: Awaited<ReturnType<typeof prepareVoteEffectCompute>> | undefined, busy = false, cancelled = false;
self.onmessage = (event: MessageEvent<Request>) => {
  const m = event.data; if (m.type !== 'vote-effect-compute') return;
  const reply = (data: unknown) => self.postMessage({ type: m.type, requestId: m.requestId, ok: true, data });
  if (m.action === 'cancel') { cancelled = true; reply(null); return; }
  void (async () => {
    if (busy) voteEffectError('BUSY', 'Compute worker already has an outstanding simulation');
    busy = true; cancelled = false;
    try {
      if (m.action === 'initialize') { prepared = await prepareVoteEffectCompute(m.packet); return reply(null); }
      if (!prepared) voteEffectError('NOT_PREPARED', 'Compute worker has not been initialized');
      const checkpoint = async () => {
        await new Promise(resolve => setTimeout(resolve, 0));
        if (cancelled) throw new DOMException('Analysis cancelled', 'AbortError');
      };
      const result = m.action === 'plan' ? await prepared.plan(m.simulation) :
        await prepared.analyze(m.simulation, m.increment, m.unavailable, checkpoint);
      if (cancelled) throw new DOMException('Analysis cancelled', 'AbortError');
      reply(result);
    } finally { busy = false; }
  })().catch(error => self.postMessage({ type: m.type, requestId: m.requestId, ok: false,
    error: errorDiagnostic(error, 'VOTE_EFFECT_COMPUTE_FAILED') }));
};

import { OperationError } from '../../core/operation-error';
import { requireCount, voteEffectError } from './contract';
import type { VoteEffectCheckpoint, VoteEffectCommitEvidence, VoteEffectSaved, VoteEffectSession, VoteEffectMutableState, VoteEffectConfiguration } from './session';
import { splitVoteEffectSession, verifySession } from './session';

/** Derived analyses own their snapshot/checkpoint. Ordinary results and drafts
 * have no foreign keys here. Each commit is a compare-and-swap transaction. */
export interface VoteEffectStore {
  readonly persistence: 'persistent' | 'temporary';
  create(session: VoteEffectSession, checkpoint: VoteEffectCheckpoint): Promise<void>;
  read(id: string, owner: string): Promise<VoteEffectSaved>;
  list(owner: string): Promise<VoteEffectSession[]>;
  commit(previousRevision: number, session: VoteEffectSession, evidence?: VoteEffectCommitEvidence): Promise<void>;
  delete(id: string, owner: string): Promise<void>;
  evidence(id: string, owner: string, phase: VoteEffectCommitEvidence['phase'], after: number, limit: number): Promise<VoteEffectEvidencePage>;
}
export interface VoteEffectEvidencePage { rows: VoteEffectCommitEvidence[]; committedThrough: number; nextAfter: number | null }
function evidenceRange(s: Pick<VoteEffectSession, 'planning' | 'aggregate'>, phase: VoteEffectCommitEvidence['phase'], after: number, limit: number) {
  requireCount(after, 'Evidence cursor'); requireCount(limit, 'Evidence page size', 1);
  if (!['planning', 'analysis'].includes(phase) || limit > 128) voteEffectError('INVALID_PAGE', 'Select a phase and at most 128 evidence rows');
  return phase === 'planning' ? s.planning.completed : s.aggregate?.completed ?? 0;
}
function evidencePage(rows: VoteEffectCommitEvidence[], committedThrough: number): VoteEffectEvidencePage {
  const last = rows.at(-1)?.simulation;
  return { rows, committedThrough, nextAfter: last !== undefined && last < committedThrough ? last : null };
}
function requireOwner<T extends { owner: string }>(s: T | undefined, owner: string): asserts s is T {
  if (!s || s.owner !== owner) voteEffectError('NOT_FOUND', 'Analysis does not exist for this owner');
}
function requireRevision(old: VoteEffectMutableState | undefined, s: VoteEffectSession, revision: number) {
  requireOwner(old, s.owner);
  if (old.id !== s.id || old.revision !== revision || s.revision !== revision + 1 || old.configurationSha256 !== s.configurationSha256)
    voteEffectError('STALE_COMMIT', 'Analysis changed in another execution; reload its committed state');
}
export class MemoryVoteEffectStore implements VoteEffectStore {
  readonly persistence = 'temporary' as const;
  private entries = new Map<string, { session: VoteEffectSession; checkpoint: VoteEffectCheckpoint; evidence: VoteEffectCommitEvidence[] }>();
  async import(saved: VoteEffectSaved) {
    // Evidence may be a one-use stream. Validate exactly the detached copy that
    // will be adopted, without touching the previous durable session.
    const evidence: VoteEffectCommitEvidence[] = [];
    for await (const e of saved.evidence) evidence.push(structuredClone(e));
    const copy = structuredClone({ session: saved.session, checkpoint: saved.checkpoint, evidence });
    await verifySession(copy);
    if (this.entries.has(copy.session.id)) voteEffectError('ALREADY_EXISTS', 'Analysis ID already exists');
    this.entries.set(copy.session.id, copy);
  }
  async create(session: VoteEffectSession, checkpoint: VoteEffectCheckpoint) {
    if (this.entries.has(session.id)) voteEffectError('ALREADY_EXISTS', 'Analysis ID already exists');
    this.entries.set(session.id, structuredClone({ session, checkpoint, evidence: [] }));
  }
  async read(id: string, owner: string): Promise<VoteEffectSaved> {
    const saved = this.entries.get(id); requireOwner(saved?.session, owner); return structuredClone(saved!);
  }
  async list(owner: string) { return structuredClone([...this.entries.values()].map(s => s.session).filter(s => s.owner === owner)); }
  async commit(revision: number, session: VoteEffectSession, evidence?: VoteEffectCommitEvidence) {
    const saved = this.entries.get(session.id); requireRevision(saved?.session, session, revision);
    const state = structuredClone(splitVoteEffectSession(session).state);
    saved!.session = { ...saved!.session, ...state };
    if (evidence) saved!.evidence.push(structuredClone(evidence));
  }
  async delete(id: string, owner: string) { requireOwner(this.entries.get(id)?.session, owner); this.entries.delete(id); }
  async evidence(id: string, owner: string, phase: VoteEffectCommitEvidence['phase'], after: number, limit: number) {
    const saved = this.entries.get(id); requireOwner(saved?.session, owner);
    const through = evidenceRange(saved!.session, phase, after, limit);
    const offset = phase === 'planning' ? 0 : saved!.session.planning.completed;
    return structuredClone(evidencePage(saved!.evidence.slice(offset + Math.min(after, through), offset + Math.min(after + limit, through)), through));
  }
}
const value = <T>(r: IDBRequest<T>) => new Promise<T>((resolve, reject) => {
  r.onsuccess = () => resolve(r.result); r.onerror = () => reject(r.error);
});
const done = (t: IDBTransaction) => new Promise<void>((resolve, reject) => {
  t.oncomplete = () => resolve(); t.onabort = () => reject(t.error ?? new Error('Analysis transaction aborted'));
  t.onerror = () => undefined;
});
function storageError(error: unknown): never {
  if (error instanceof OperationError) throw error;
  throw new OperationError(error instanceof DOMException && error.name === 'QuotaExceededError'
    ? 'VOTE_EFFECT_STORAGE_QUOTA' : 'VOTE_EFFECT_STORAGE_FAILED',
  'Could not persist analysis; the preceding committed prefix remains available', { cause: error });
}
export class IndexedDBVoteEffectStore implements VoteEffectStore {
  readonly persistence = 'persistent' as const;
  private database?: Promise<IDBDatabase>;
  constructor(private readonly name = 'elezioni-vote-effect-v1') {}
  private open() {
    return this.database ??= new Promise<IDBDatabase>((resolve, reject) => {
      const r = indexedDB.open(this.name, 1);
      r.onupgradeneeded = () => {
        r.result.createObjectStore('sessions', { keyPath: 'id' });
        r.result.createObjectStore('configurations');
        r.result.createObjectStore('checkpoints'); r.result.createObjectStore('evidence');
      };
      r.onsuccess = () => { r.result.onversionchange = () => { r.result.close(); this.database = undefined; }; resolve(r.result); };
      r.onerror = () => { this.database = undefined; reject(r.error); };
      r.onblocked = () => { this.database = undefined; reject(new Error('Analysis database upgrade blocked')); };
    }).catch(storageError);
  }
  private async write(action: (t: IDBTransaction) => Promise<void>) {
    const db = await this.open(), tx = db.transaction(['sessions', 'configurations', 'checkpoints', 'evidence'], 'readwrite');
    const completion = done(tx); void completion.catch(() => undefined);
    try { await action(tx); await completion; }
    catch (error) { try { tx.abort(); } catch { /* Already aborted/completed. */ } await completion.catch(() => undefined); storageError(error); }
  }
  async create(session: VoteEffectSession, checkpoint: VoteEffectCheckpoint) {
    await this.write(async t => {
      const sessions = t.objectStore('sessions');
      if (await value(sessions.get(session.id))) voteEffectError('ALREADY_EXISTS', 'Analysis ID already exists');
      const { configuration, state } = splitVoteEffectSession(session);
      sessions.add(state); t.objectStore('configurations').add(configuration, session.id);
      t.objectStore('checkpoints').add(checkpoint, session.id);
    });
  }
  async read(id: string, owner: string): Promise<VoteEffectSaved> {
    try {
      const db = await this.open(), tx = db.transaction(['sessions', 'configurations', 'checkpoints'], 'readonly');
      const [state, configuration, checkpoint] = await Promise.all([value<VoteEffectMutableState>(tx.objectStore('sessions').get(id)),
        value<VoteEffectConfiguration>(tx.objectStore('configurations').get(id)), value<VoteEffectCheckpoint>(tx.objectStore('checkpoints').get(id))]);
      requireOwner(state, owner);
      if (!checkpoint || !configuration) voteEffectError('INVALID_CHECKPOINT', 'Analysis-owned preparation checkpoint or configuration is missing');
      return { session: { ...state, ...configuration }, checkpoint, evidence: this.scan(id, state.revision) };
    } catch (error) { storageError(error); }
  }
  private async *scan(id: string, revision: number): AsyncGenerator<VoteEffectCommitEvidence> {
    const db = await this.open(); let after: IDBValidKey = [id, -1, 0];
    for (;;) {
      const tx = db.transaction('evidence', 'readonly');
      const rows: { key: IDBValidKey; revision: number; body: VoteEffectCommitEvidence }[] = await value(tx.objectStore('evidence')
        .getAll(IDBKeyRange.bound(after, [id, 2, 0], true, true), 64));
      if (!rows.length) return;
      for (const row of rows) { if (row.revision <= revision) yield row.body; }
      after = rows[rows.length - 1].key;
    }
  }
  async list(owner: string) {
    try {
      const db = await this.open(), tx = db.transaction(['sessions', 'configurations']);
      const states = (await value<VoteEffectMutableState[]>(tx.objectStore('sessions').getAll())).filter(s => s.owner === owner);
      return await Promise.all(states.map(async state => {
        const configuration = await value<VoteEffectConfiguration>(tx.objectStore('configurations').get(state.id));
        if (!configuration) voteEffectError('INVALID_CHECKPOINT', 'Analysis configuration is missing');
        return { ...state, ...configuration };
      }));
    } catch (error) { storageError(error); }
  }
  async evidence(id: string, owner: string, phase: VoteEffectCommitEvidence['phase'], after: number, limit: number) {
    try {
      const db = await this.open(), tx = db.transaction(['sessions', 'evidence']);
      const s = await value<VoteEffectMutableState>(tx.objectStore('sessions').get(id)); requireOwner(s, owner);
      const through = evidenceRange(s, phase, after, limit);
      if (after >= through) return evidencePage([], through);
      const at = phase === 'planning' ? 0 : 1;
      const rows = await value<{ body: VoteEffectCommitEvidence }[]>(tx.objectStore('evidence')
        .getAll(IDBKeyRange.bound([id, at, after], [id, at, through], true, false), limit));
      return evidencePage(rows.map(r => r.body), through);
    } catch (error) { storageError(error); }
  }
  async commit(revision: number, session: VoteEffectSession, evidence?: VoteEffectCommitEvidence) {
    await this.write(async t => {
      const store = t.objectStore('sessions'), old = await value<VoteEffectMutableState>(store.get(session.id));
      requireRevision(old, session, revision); store.put(splitVoteEffectSession(session).state);
      if (evidence) {
        const key = [session.id, evidence.phase === 'planning' ? 0 : 1, evidence.simulation];
        t.objectStore('evidence').add({ key, revision: session.revision, body: evidence }, key);
      }
    });
  }
  async delete(id: string, owner: string) {
    await this.write(async t => {
      requireOwner(await value<VoteEffectMutableState>(t.objectStore('sessions').get(id)), owner);
      t.objectStore('sessions').delete(id); t.objectStore('configurations').delete(id); t.objectStore('checkpoints').delete(id);
      t.objectStore('evidence').delete(IDBKeyRange.bound([id, -1, 0], [id, 2, 0]));
    });
  }
  close() { void this.database?.then(db => db.close()); this.database = undefined; }
}

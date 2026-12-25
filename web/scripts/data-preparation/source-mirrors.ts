/** Acquisition locations only; source manifests remain the authority for bytes. */
import mirrors from '../../../data/source-mirrors.json' with { type: 'json' };
import type { Source } from './sources';

export type SourceOrigin = 'upstream' | 'mirror';

export function sourceOrigin(): SourceOrigin {
  const origin = process.env.ELEZIONI_SOURCE_ORIGIN ?? 'upstream';
  if (origin !== 'upstream' && origin !== 'mirror')
    throw new Error('ELEZIONI_SOURCE_ORIGIN must be upstream or mirror');
  return origin;
}

export function sourceMirrorUrl(source: Source): string | undefined {
  if (!mirrors.sourceIds.includes(source.id)) return undefined;
  // Assets use the pinned cache filename; nested source paths are not asset names.
  if (!source.path || /[\\/]/.test(source.path)) throw new Error(`Invalid mirror asset name: ${source.path}`);
  return `https://github.com/${mirrors.repository}/releases/download/${encodeURIComponent(mirrors.tag)}/${encodeURIComponent(source.path)}`;
}

export function mirroredSources(sources: Source[]): Source[] {
  if (mirrors.schemaVersion !== 1 || new Set(mirrors.sourceIds).size !== mirrors.sourceIds.length)
    throw new Error('Invalid source mirror configuration');
  return mirrors.sourceIds.map(id => {
    const matches = sources.filter(source => source.id === id);
    if (matches.length !== 1) throw new Error(`Mirror requires one pinned source: ${id}`);
    sourceMirrorUrl(matches[0]);
    return matches[0];
  });
}

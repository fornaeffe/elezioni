import type { CompactSource, SourceChoice, SourcePoll } from '../../../src/lib/politics/reform-2026/vote-share/source-types';

export type RetiredChoice = Omit<SourceChoice, 'specialBallot'> & {
  members: string[]; method: string; citations: string[]; opaque: boolean;
};
type RetiredPoll = Omit<SourcePoll, 'normalized'> & {
  normalized: (SourcePoll['normalized'][number] & { members: string[] })[];
};

export type RetiredCompactSource = Omit<CompactSource, 'payload'> & {
  payload: Omit<CompactSource['payload'], 'choices' | 'polls'> & { choices: RetiredChoice[]; polls: RetiredPoll[] };
};

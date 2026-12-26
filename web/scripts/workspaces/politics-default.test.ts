import { describe, expect, it } from 'vitest';
import { existsSync, readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { readFile } from 'node:fs/promises';
import { authoredPoliticsDefault, createDefaultCommonPoliticsScenario } from '../../src/lib/politics/scenario/defaults';
import { declaredAssets, verifyAssetBytes } from '../../src/lib/politics/scenario/dependencies';
import { REFORM, ROSATELLUM } from '../../src/lib/politics/scenario/schema';
import { parsePoliticsScenario } from '../../src/lib/politics/scenario/validation';
import { reformDefaultInputs, releasedDefault, validateAuthoredPolitics } from './politics-default';
import { decodeState } from '../../src/lib/politics/reform-2026/vote-share/state-codec';
import type { ReleaseCatalog, ScenarioState } from '../../src/lib/politics/reform-2026/vote-share/release';
import type { ReformAssemblyContext } from '../../src/lib/politics/reform-2026/generation-types';
import { loadExecutionData } from '../../src/lib/politics/execution/assets';
import { requireFastScenario } from '../../src/lib/politics/reform-2026/vote-share/scenario';

const root = fileURLToPath(new URL('../../../', import.meta.url)), s = authoredPoliticsDefault;
describe('single authored politics default', () => {
  it('materializes the approved law/model, run and candidature choices', () => {
    expect(s.id).toBe('politics-default-v1'); expect(s.name).toBe('Politiche — scenario nazionale');
    expect([s.electionDate,s.referenceDate,s.renewal]).toEqual(['2027-09-25','2026-11-15','joint']);
    expect(s.history.polls.selected).toEqual(expect.arrayContaining([
      'pcm-14387-q1','pcm-14389-q1','pcm-14398-q1','pcm-14400-q3','pcm-14411-q1',
      'pcm-14419-q1','pcm-14420-q1','pcm-14421-q1','pcm-14423-q1','pcm-14424-q4',
    ]));
    expect(s.selection).toEqual({ scrutiny:{id:REFORM,version:'1.0.0'},generatorsByLaw:{[ROSATELLUM]:{id:'M01',version:'2.0.0'},[REFORM]:{id:'M02',version:'3.0.0'}} });
    expect(s.execution).toEqual({simulations:10,fittingSeed:'fast-share-default-fit-v1',simulationSeed:'fast-share-default-v1',workers:{kind:'auto',policy:'model-aware-v1'}});
    expect(s.lawSettings[ROSATELLUM].candidateGeneration).toEqual({uninominalToPlurinominalShare:0.35,plurinominalCandidacyCountShares:[0.875,0.0625,0.025,0.0125,0.025]});
    expect(s.lawSettings[REFORM].candidateGeneration).toEqual({reuseProbability:0.2,maximumOrdinaryCandidacies:5,bonusPolicy:'reference-proportional-v1'});
    expect(s.modelSettings.M02).toMatchObject({forecast:'bounded-mass-pair-field-v2',forecastScale:1.5,profileRegionCorrelation:0.25,forecastReference:'conditional'});
    expect(s.modelSettings.M02.uncertaintyMultipliers).toHaveLength(48);
    expect(s.modelSettings.M02.uncertaintyMultipliers.every(m=>m.national===1&&m.local===1)).toBe(true);
    expect(s.history.pooling.some(p=>p.id==='historical-rest'&&p.members.length>0)).toBe(true);
    const allocationProxies = s.history.sourceMemberships.filter(row => Object.keys(row.m01Fractions ?? {}).some(id => !row.members.includes(id)));
    expect(allocationProxies.map(row => row.m01Fractions)).toEqual([{ 'new:team-k': 1 }]);
    const membership = (id: string) => s.history.sourceMemberships.find(row => row.choiceId === id);
    expect(membership('camera-2018:4ab230cc6793abc2')?.members).toEqual(['m5s']);
    const centreRight = membership('senato-2022:e2cc7bf50cde4aae');
    expect(centreRight?.members).toEqual(['fdi', 'fi-pdl', 'lega', 'noi-residual', 'scelta-civica', 'udc']);
    expect(membership('camera-2022:e2cc7bf50cde4aae')?.m01Fractions).toEqual(centreRight?.m01Fractions);
    expect(s.modelSettings.M01.supplementalPolls.length).toBeGreaterThan(0);
    expect(s.candidates).toEqual([]); expect(s.lawSettings[REFORM].suppliedVotes).toEqual([]);
  });
  it('stores the entire approved palette once and retains explicit chamber references and SDs', () => {
    expect(Object.fromEntries(s.subjects.lists.map(l => [l.id, l.color]))).toEqual({
      fdi: '#003366', fi: '#0088CC', lega: '#008040', 'noi-moderati': '#2456A6',
      udc: '#5DADE2', 'sud-chiama-nord': '#F28C28', 'cdx-vda': '#315A8A',
      pd: '#D71920', m5s: '#F5C400', avs: '#4A9F38', 'italia-viva': '#D6348A',
      'europa-piu-uno-cd': '#E5B700', 'progetto-civico-psi': '#E65B50',
      'csx-vda': '#B83B45', 'azione-libdem': '#0066A1', 'futuro-nazionale': '#172B50',
      'pap-prc': '#B5121B', ora: '#FFE000', dsp: '#800020', uv: '#A6192E',
      'svp-patt': '#252525', 'team-k': '#F2B800', freiheitlichen: '#1976BC',
      'suedtiroler-freiheit': '#D52B2E',
    });
    expect(Object.fromEntries(s.subjects.coalitions.map(c => [c.id, c.color]))).toEqual({
      centrodestra: '#2563EB', centrosinistra: '#DC2626',
    });
    const camera = s.nonValidReferences.find(r=>r.channel==='camera')!, senato=s.nonValidReferences.find(r=>r.channel==='senato')!;
    expect(camera.mean).not.toBe(senato.mean);
    expect(camera.uncertainty?.sdPercentagePoints).toBe(0);
    expect(s.references.some(r=>r.uncertainty!.sdPercentagePoints>0)).toBe(true);
    for(const law of [ROSATELLUM,REFORM] as const) expect(s.lawSettings[law].filings.map(f=>f.listId).sort()).toEqual(s.subjects.lists.map(l=>l.id).sort());
    expect(s.lawSettings[ROSATELLUM].filings.some(f=>f.locations.some(l=>l.level==='uninominal'))).toBe(true);
    expect(s.lawSettings[ROSATELLUM].filings.flatMap(f=>f.locations).every(l=>l.geographyVersion===s.data.lawAssets[ROSATELLUM].geography.version)).toBe(true);
    const copy = createDefaultCommonPoliticsScenario();
    const another = createDefaultCommonPoliticsScenario();
    const originalList = s.subjects.lists.find(l => l.id === 'fdi')!;
    const copiedList = copy.subjects.lists.find(l => l.id === 'fdi')!;
    expect(copiedList).toEqual(originalList);
    expect(copiedList).not.toBe(originalList);
    expect(copiedList).not.toBe(another.subjects.lists.find(l => l.id === 'fdi'));
  });
  it('rejects missing pins and incomplete baseline selections without default substitution', () => {
    const copy:any=createDefaultCommonPoliticsScenario(); delete copy.data.lawAssets[ROSATELLUM].seats;
    expect(()=>parsePoliticsScenario(copy)).toThrow();
    copy.data=s.data; delete copy.selection.generatorsByLaw[ROSATELLUM];
    expect(()=>parsePoliticsScenario(copy)).toThrow();
  });
});

const hasData = declaredAssets(s).every(p=>existsSync(resolve(root,'web/static',p.uri))) && existsSync(resolve(root,'web/static/data/reform-2026/fast-share/candidate.json'));
describe.skipIf(!hasData)('authored production packaging (requires npm run data:prepare)', () => {
  const asset = async (pin:typeof s.data.historical)=>new Uint8Array(await readFile(resolve(root,'web/static',pin.uri)));
  const dir=resolve(root,'web/static/data/reform-2026/fast-share'),read=async(path:string)=>new Uint8Array(await readFile(resolve(dir,path)));
  const readers={implementationId:'test',asset,sourceChunk:read};
  it('checks every declared pin, all four supported pairs, and fails closed on corrupted/incompatible data', async () => {
    for(const pin of declaredAssets(s)) await verifyAssetBytes(pin,await asset(pin));
    await validateAuthoredPolitics(s,readers);
    await expect(validateAuthoredPolitics(s,{...readers,asset:async()=>new Uint8Array([0])})).rejects.toThrow('CHECKSUM');
    const copy:any=createDefaultCommonPoliticsScenario(); copy.data.lawAssets[ROSATELLUM].models.M01=[];
    await expect(validateAuthoredPolitics(copy,readers)).rejects.toThrow('MODEL_ASSET_CONTRACT');
  });
  it('packages the same authored statistical/legal inputs and colors; edits propagate without another choice set', async () => {
    const data=await loadExecutionData(s,readers),context={seats:data.seats,models:data.parameters.models} as ReformAssemblyContext;
    const input=await reformDefaultInputs(s,readers,context);
    const namedChoices = data.domain.sources.flatMap(source =>
      source.choiceIds.filter(id => !source.residualChoiceIds?.includes(id)));
    expect(Object.keys(input.inputs.selection.sourceMemberships).sort()).toEqual(namedChoices.sort());
    expect(s.history.sourceMemberships.every(row => row.members.length > 0 && row.m01Fractions)).toBe(true);
    expect(s.subjects.components.map(c => c.id)).toContain('poll-only-schierarsi');
    expect(input.inputs.selection.components).toContain('poll-only-schierarsi');
    const later = { ...s, referenceDate: '2026-10-19', history: { ...s.history, polls: { ...s.history.polls,
      selected: s.history.polls.selected.filter(id => id !== 'pcm-14423-q1') } } };
    const laterInput = await reformDefaultInputs(later, readers, context);
    expect(laterInput.inputs.selection.components).not.toContain('poll-only-schierarsi');
    const pointer=JSON.parse(readFileSync(resolve(dir,'candidate.json'),'utf8'));
    const catalog=(await decodeState<ReleaseCatalog>(pointer.catalog,read,'fast-share-catalog')).state;
    const installed=(await decodeState<ScenarioState>(catalog.assets.scenario,read,'fast-share-scenario')).state.scenario;
    const projected=releasedDefault(s,input,installed.data,installed.models.generationImplementationId!);
    expect(requireFastScenario(projected)).toEqual(projected);
    expect(installed).toEqual(projected);
    const copy:any=createDefaultCommonPoliticsScenario(); copy.name='Edited source';copy.subjects.lists.find((l: { id: string }) => l.id === 'fdi').color='#112233';copy.execution.simulationSeed='edited';
    const changed=releasedDefault(copy,await reformDefaultInputs(copy,readers,context),installed.data,installed.models.generationImplementationId!);
    expect(changed.presentation.name).toBe('Edited source');expect(changed.seed).toBe('edited');
    expect(changed.presentation.lists.filter(l=>l.id==='fdi').map(l=>l.color)).toEqual(['#112233','#112233']);
  });
});

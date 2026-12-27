import { fixture } from '../../src/lib/politics/scenario/scenario.fixture';
import { REFORM, ROSATELLUM } from '../../src/lib/politics/scenario/schema';
import { newResultStorage, saveStoredResult, appendResultBatch, deleteStoredResult } from '../../src/lib/core/result-store';
import type { StoredResult } from '../../src/lib/core/result-record-types';
import { handleResultService } from '../../src/lib/workers/result-service';
import { reformSeriesTable, reformSeriesColumns } from '../../src/lib/politics/reform-2026/result-series';
import type { ResultTable } from '../../src/lib/core/result-table';
self.onmessage = async () => {
    try {
        const observations = [];
        for (const law of [REFORM, ROSATELLUM] as const) {
            const base = fixture().scenario;
            const scenario = { ...base, subjects: { ...base.subjects, coalitions: [], lists: [{ ...base.subjects.lists[0], id: 'x', coalitionId: null }] },
                lawSettings: { ...base.lawSettings, [law]: { ...base.lawSettings[law], filings: [] } } };
            const id = crypto.randomUUID(), owner = 'majority-storage-fixture';
            // Intentionally minimal synthetic session: tests persistence/query, not archive validation.
            const record = { id, owner, scenario, exports: [], politics: { checkpoint: null, run: { executedScenario: scenario, execution: { scrutiny: { id: law, version: '1.0.0' } } } },
                result: { type: 'result', status: 'completed', completedSimulations: 1000, tables: [], warnings: [], benchmark: { simulations: 1000 }, storage: newResultStorage(id) } } as unknown as StoredResult;
            await saveStoredResult(record);
            const table: ResultTable = { name: reformSeriesTable, columns: reformSeriesColumns, rows: [] };
            for (let sim = 1; sim <= 1000; sim++) {
                if (sim === 3)
                    continue;
                for (const chamber of ['camera', 'senato'])
                    for (const kind of ['list', 'subject']) {
                        const count = chamber === 'camera' ? (kind === 'list' ? 200 : 220) : (kind === 'list' ? 100 : 110);
                        table.rows.push({ Simulation: sim, Chamber: chamber, Kind: kind, Owner: 'list:x', College: null, Territory: null, Name: 'X', Color: '#123456', Order: 0,
                            Votes: 10, 'Valid votes': 100, 'Vote share %': 10, Elected: sim === 2 && chamber === 'camera' ? null : count, Confirmed: count, Ordinary: count, Bonus: 0, Special: 0, TAA: 0, Entitled: null });
                    }
            }
            await appendResultBatch(record, [table], [], 1000);
            record.result.storage!.state = 'complete';
            record.result.storage!.completedSimulations = 999;
            await saveStoredResult(record);
            const call = (action: Parameters<typeof handleResultService>[0]['action'], extra: object = {}) => handleResultService({ type: 'result-service', requestId: 1, action, resultId: id, owner, ...extra });
            const started = performance.now();
            const manual = await call('statistics-majority', { majorityUnits: ['list:x'] });
            const singleCatalogue = await call('statistics-majority', { simulation: 2 });
            const single = await call('statistics-majority', { simulation: 2, majorityUnits: ['list:x'] });
            const missing = await call('statistics-majority', { simulation: 3, majorityUnits: ['list:x'] });
            const singleSuggested = await call('statistics-majority-suggestions', { simulation: 2, majorityLevels: [0.5] });
            const invalidSimulation = await call('statistics-majority', { simulation: 1001 });
            const updates: unknown[] = [];
            const suggested = await handleResultService({ type: 'result-service', requestId: 2, action: 'statistics-majority-suggestions', resultId: id, owner }, undefined, update => updates.push(update));
            const foreign = await call('statistics-majority', { owner: 'foreign' });
            const invalid = await call('statistics-majority', { majorityUnits: ['invented'] });
            const pending = call('statistics-majority-suggestions', { majorityJob: 'cancel-me' });
            await new Promise(resolve => setTimeout(resolve, 0));
            await call('statistics-majority-cancel', { majorityJob: 'cancel-me' });
            const cancelled = await pending;
            observations.push({ law, manual, singleCatalogue, single, missing, singleSuggested, invalidSimulation, suggested, updates, foreign, invalid, cancelled, elapsedMs: performance.now() - started });
            await deleteStoredResult(id, owner);
        }
        self.postMessage({ observations });
    }
    catch (error) {
        self.postMessage({ error: String(error) });
    }
};

/** A diagnostic navigation request, independent of either result view's controls. */
export interface ResultInspection {
  simulation: number;
  chamber?: string;
}

/** Return navigation lives only as long as its originating control. */
export type InspectSimulation = (
  simulation: number,
  chamber?: string,
  source?: HTMLButtonElement,
) => (() => void) | void;

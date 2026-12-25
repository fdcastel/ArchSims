import { ahmesSamples } from './ahmes';
import { cesarSamples } from './cesar';
import { neanderSamples } from './neander';
import { ramsesSamples } from './ramses';
import type { Sample, SampleMachine } from './types';

export type { Sample, SampleMachine } from './types';

/** Each machine opens with the first one of its list. */
export const SAMPLES_BY_MACHINE: Record<SampleMachine, readonly Sample[]> = {
  neander: neanderSamples,
  ahmes: ahmesSamples,
  ramses: ramsesSamples,
  cesar: cesarSamples,
};

export const defaultSampleFor = (machine: SampleMachine): Sample => SAMPLES_BY_MACHINE[machine][0]!;

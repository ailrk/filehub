/*
 * A simulated network of replicas for state-based CRDTs.
 *
 * Replicas make local edits and broadcast their whole state. The network
 * delays, reorders, duplicates and drops messages. At the end everyone syncs
 * once with everyone, and we check that all replicas agree.
 *
 * The simulation is itself a generator: every random decision (which replica
 * acts, which edit, which message arrives) is a choice, so a failing history
 * shrinks to a minimal one like any other value.
 *
 *   forAll(simulation(model, { replicas: 3 }), converged(model));
 */

import { isDeepStrictEqual } from 'node:util';
import { bool, int, type Gen, type Source } from './gen.ts';

export interface Model<S, Op> {
  /** Initial state of replica `index` (may be random, e.g. a clock skew). */
  init(index: number): Gen<S>;
  /** An edit this replica could make now. */
  genOp(state: S): Gen<Op>;
  /** Apply a local edit at virtual time `now` (ms). */
  apply(state: S, op: Op, now: number): S;
  /** Receive another replica's state. */
  receive(state: S, incoming: S, now: number): S;
  /** The part of the state that must converge (e.g. without per-replica clocks). */
  observe(state: S): unknown;
}

export interface SimOptions {
  replicas?: number;
  maxSteps?: number;
  pDrop?: number;
  pDuplicate?: number;
  /** Max delivery delay, in steps. */
  maxDelay?: number;
}

export type SimEvent<Op> =
  | { kind: 'edit'; replica: number; time: number; op: Op }
  | { kind: 'deliver'; from: number; to: number; time: number }
  | { kind: 'drop'; from: number; to: number };

export interface Trace<S, Op> {
  events: SimEvent<Op>[];
  final: S[];
}

interface Message<S> { from: number; to: number; state: S; dueStep: number }

export function simulation<S, Op>(model: Model<S, Op>, opts: SimOptions = {}): Gen<Trace<S, Op>> {
  const { replicas = 3, maxSteps = 30, pDrop = 0.1, pDuplicate = 0.1, maxDelay = 4 } = opts;
  const keepGoing = bool(0.9);
  const shouldDrop = bool(pDrop);
  const shouldDuplicate = bool(pDuplicate);
  const delay = int(0, maxDelay);

  return (src: Source) => {
    const states: S[] = [];
    for (let i = 0; i < replicas; i++) states.push(model.init(i)(src));
    const inFlight: Message<S>[] = [];
    const events: SimEvent<Op>[] = [];
    let time = 1000;

    const broadcast = (from: number, step: number) => {
      for (let to = 0; to < replicas; to++) {
        if (to === from) continue;
        if (shouldDrop(src)) { events.push({ kind: 'drop', from, to }); continue; }
        const copies = shouldDuplicate(src) ? 2 : 1;
        for (let k = 0; k < copies; k++) {
          inFlight.push({ from, to, state: states[from], dueStep: step + delay(src) });
        }
      }
    };

    for (let step = 0; step < maxSteps && keepGoing(src); step++) {
      time += int(0, 50)(src);
      const due = inFlight.filter(m => m.dueStep <= step);
      // Shrinks towards local edits (choice 0) rather than deliveries.
      if (due.length === 0 || int(0, 1)(src) === 0) {
        const r = int(0, replicas - 1)(src);
        const op = model.genOp(states[r])(src);
        states[r] = model.apply(states[r], op, time);
        events.push({ kind: 'edit', replica: r, time, op });
        broadcast(r, step);
      } else {
        const msg = due[int(0, due.length - 1)(src)];
        inFlight.splice(inFlight.indexOf(msg), 1);
        states[msg.to] = model.receive(states[msg.to], msg.state, time);
        events.push({ kind: 'deliver', from: msg.from, to: msg.to, time });
      }
    }

    // Final sync: every replica receives every other's current state once.
    // Each ends with the join of all states, so with a correct merge they agree.
    time += 1;
    const snapshot = states.slice();
    for (let to = 0; to < replicas; to++) {
      for (let from = 0; from < replicas; from++) {
        if (from !== to) states[to] = model.receive(states[to], snapshot[from], time);
      }
    }
    return { events, final: states };
  };
}

/** Property: after the final sync, every replica observes the same thing. */
export function converged<S, Op>(model: Model<S, Op>) {
  return (trace: Trace<S, Op>): void => {
    const views = trace.final.map(s => model.observe(s));
    for (let i = 1; i < views.length; i++) {
      if (!isDeepStrictEqual(views[0], views[i])) {
        throw new Error(`replica 0 and replica ${i} disagree after full sync`);
      }
    }
  };
}

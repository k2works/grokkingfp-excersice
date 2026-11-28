/**
 * Effect を使うテストの共通ヘルパー。
 */
import { Effect, Fiber } from 'effect'
import { TestClock } from 'effect/testing'

export const run = <A, E>(effect: Effect.Effect<A, E>): Promise<A> =>
  Effect.runPromise(effect)

/**
 * 仮想時間で実行する。
 * effect を Fiber で起動し、時計を ms だけ進めてから結果を待つ。
 */
export const runWithTestClock = <A, E>(
  effect: Effect.Effect<A, E>,
  ms: number
): Promise<A> =>
  Effect.runPromise(
    Effect.gen(function* () {
      const fiber = yield* Effect.forkChild(effect)
      yield* TestClock.adjust(ms)
      return yield* Fiber.join(fiber)
    }).pipe(Effect.provide(TestClock.layer()))
  )

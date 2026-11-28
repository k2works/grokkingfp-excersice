/**
 * 第10章: 並行・並列処理のテスト
 *
 * 時間に依存するテストは TestClock の仮想時間で実行する。
 */

import { describe, it, expect } from 'vitest'
import { Effect, Option, Ref } from 'effect'
import * as C from '../src/ch10_concurrent.js'
import { run, runWithTestClock } from './support.js'

const after = <A>(ms: number, value: A) =>
  Effect.succeed(value).pipe(Effect.delay(ms))

/** 同時実行数の最大値を記録する */
const tracker = () => {
  let running = 0
  let max = 0
  const task = Effect.suspend(() => {
    max = Math.max(max, ++running)
    return Effect.sleep(10).pipe(
      Effect.andThen(
        Effect.sync(() => {
          running--
        })
      )
    )
  })
  return { task, max: () => max }
}

describe('第10章: 並行・並列処理', () => {
  describe('10.1 Ref', () => {
    it('並行に更新しても値は失われない', async () => {
      await expect(run(C.countConcurrently(1000))).resolves.toBe(1000)
    })

    it('modify は戻り値と新しい状態を同時に決める', async () => {
      const program = Effect.gen(function* () {
        const counter = yield* Ref.make(1)
        const ids = [yield* C.nextId(counter), yield* C.nextId(counter)]
        return { ids, next: yield* Ref.get(counter) }
      })
      await expect(run(program)).resolves.toEqual({
        ids: ['id-1', 'id-2'],
        next: 3,
      })
    })
  })

  describe('10.2 並列実行', () => {
    it('parSequence は順序を保ち、並列に実行する', async () => {
      const effect = C.parSequence([after(100, 1), after(50, 2)])
      // 逐次実行なら 150ms 必要になる
      await expect(runWithTestClock(effect, 100)).resolves.toEqual([1, 2])
    })

    it('parSequence は失敗すると残りを中断する', async () => {
      let completed = false
      const slow = Effect.sleep(100).pipe(
        Effect.andThen(
          Effect.sync(() => {
            completed = true
          })
        )
      )
      const failing = Effect.fail('boom').pipe(Effect.delay(10))
      const program = Effect.flip(C.parSequence([slow, failing]))
      await expect(runWithTestClock(program, 200)).resolves.toBe('boom')
      expect(completed).toBe(false)
    })

    it('parTraverse', async () => {
      await expect(
        run(C.parTraverse([1, 2, 3], (n) => Effect.succeed(n * 2)))
      ).resolves.toEqual([2, 4, 6])
    })

    it('race は最初に完了した結果を返す', async () => {
      await expect(
        runWithTestClock(C.race([after(100, 'slow'), after(10, 'fast')]), 100)
      ).resolves.toBe('fast')
    })

    it('raceSuccess は最初の成功を返す', async () => {
      const effect = C.raceSuccess<string, string>([
        Effect.fail('early failure'),
        after(10, 'ok'),
      ])
      await expect(runWithTestClock(effect, 10)).resolves.toEqual(
        Option.some('ok')
      )
    })

    it('raceSuccess は全て失敗・空の場合 None', async () => {
      await expect(run(C.raceSuccess([Effect.fail('a')]))).resolves.toEqual(
        Option.none()
      )
      await expect(run(C.raceSuccess([]))).resolves.toEqual(Option.none())
    })
  })

  describe('10.3 Fiber', () => {
    it('forkAndJoin は両方の結果を返す', async () => {
      const effect = C.forkAndJoin(after(10, 1), after(20, 'two'))
      await expect(runWithTestClock(effect, 20)).resolves.toEqual([1, 'two'])
    })

    it('runFor は指定時間後に Fiber を中断する', async () => {
      let ticks = 0
      const ticker = Effect.sleep(10).pipe(
        Effect.andThen(Effect.sync(() => ticks++)),
        Effect.forever
      )
      await runWithTestClock(C.runFor(ticker, 55), 200)
      expect(ticks).toBe(5)
    })
  })

  describe('10.4 繰り返し', () => {
    it('repeatTimes は指定回数実行する', async () => {
      let count = 0
      const effect = Effect.sync(() => count++)
      await run(C.repeatTimes(effect, 3))
      await run(C.repeatTimes(effect, 0))
      expect(count).toBe(3)
    })

    it('collectWithInterval', async () => {
      let n = 0
      const effect = C.collectWithInterval(
        Effect.sync(() => ++n),
        100,
        3
      )
      await expect(runWithTestClock(effect, 1000)).resolves.toEqual([1, 2, 3])
    })

    it('collectForDuration', async () => {
      let n = 0
      const effect = C.collectForDuration(
        Effect.sync(() => ++n),
        100,
        250
      )
      await expect(runWithTestClock(effect, 250)).resolves.toEqual([1, 2, 3])
    })
  })

  describe('10.5 チェックイン集計', () => {
    const tokyo = C.createCity('Tokyo')
    const osaka = C.createCity('Osaka')

    it('topCities はチェックイン数の降順で返す', () => {
      const checkIns = new Map([
        ['Kyoto', 30],
        ['Tokyo', 100],
        ['Osaka', 50],
      ])
      expect(C.topCities(checkIns, 2)).toEqual([
        C.createCityStats(tokyo, 100),
        C.createCityStats(osaka, 50),
      ])
    })

    it('storeCheckIn と updateRanking', async () => {
      const program = Effect.gen(function* () {
        const checkIns = yield* Ref.make<ReadonlyMap<string, number>>(new Map())
        const ranking = yield* Ref.make<readonly C.CityStats[]>([])
        yield* C.parTraverse([tokyo, osaka, tokyo], C.storeCheckIn(checkIns))
        yield* C.updateRanking(checkIns, ranking, 1)
        return yield* Ref.get(ranking)
      })
      await expect(run(program)).resolves.toEqual([
        C.createCityStats(tokyo, 2),
      ])
    })

    it('バックグラウンドでランキングを更新し、stop で停止する', async () => {
      const program = Effect.scoped(
        Effect.gen(function* () {
          const processing = yield* C.startProcessingCheckIns(3, 10)
          yield* processing.checkIn(tokyo)
          yield* Effect.sleep(20)
          const updated = yield* processing.currentRanking
          yield* processing.stop
          yield* processing.checkIn(osaka)
          yield* Effect.sleep(20)
          return { updated, afterStop: yield* processing.currentRanking }
        })
      )
      const expected = [C.createCityStats(tokyo, 1)]
      await expect(runWithTestClock(program, 100)).resolves.toEqual({
        updated: expected,
        afterStop: expected,
      })
    })
  })

  describe('10.6 並列サイコロ', () => {
    it('castDiceParallel', async () => {
      const rolls = await run(C.castDiceParallel(10))
      expect(rolls).toHaveLength(10)
      expect(rolls.every((r) => r >= 1 && r <= 6)).toBe(true)
    })

    it('castDiceParallelSum', async () => {
      const sum = await run(C.castDiceParallelSum(3))
      expect(sum).toBeGreaterThanOrEqual(3)
      expect(sum).toBeLessThanOrEqual(18)
    })

    it('castDiceAndStore', async () => {
      const program = Effect.gen(function* () {
        const casts = yield* Ref.make<readonly number[]>([])
        yield* C.castDiceAndStore(casts, 5)
        return yield* Ref.get(casts)
      })
      await expect(run(program)).resolves.toHaveLength(5)
    })
  })

  describe('10.7 タイムアウトと競争', () => {
    it('timeout', async () => {
      await expect(
        runWithTestClock(C.timeout(after(1000, 42), 500), 1000)
      ).resolves.toEqual(Option.none())
      await expect(
        runWithTestClock(C.timeout(after(10, 42), 500), 500)
      ).resolves.toEqual(Option.some(42))
    })

    it('timeoutWithDefault', async () => {
      await expect(
        runWithTestClock(C.timeoutWithDefault(after(1000, 42), 500, 0), 500)
      ).resolves.toBe(0)
    })

    it('raceTwo', async () => {
      await expect(
        runWithTestClock(
          C.raceTwo(after(100, 'first'), after(200, 'second')),
          200
        )
      ).resolves.toBe('first')
    })
  })

  describe('10.8 並列 Map/Reduce', () => {
    it('parMapReduce', async () => {
      const effect = C.parMapReduce(
        [1, 2, 3],
        (n) => Effect.succeed(n * 2),
        0,
        (a, b) => a + b
      )
      await expect(run(effect)).resolves.toBe(12)
    })

    it('parFilter は順序を保つ', async () => {
      const effect = C.parFilter([1, 2, 3, 4, 5], (n) =>
        after(60 - n * 10, n % 2 === 0)
      )
      await expect(runWithTestClock(effect, 60)).resolves.toEqual([2, 4])
    })
  })

  describe('10.9 同時実行数の制限', () => {
    it('parSequenceN', async () => {
      const { task, max } = tracker()
      const tasks = Array.from({ length: 10 }, () => task)
      await runWithTestClock(C.parSequenceN(tasks, 3), 100)
      expect(max()).toBe(3)
    })

    it('makeLimiter は複数の呼び出しで上限を共有する', async () => {
      const { task, max } = tracker()
      const program = Effect.gen(function* () {
        const limit = yield* C.makeLimiter(2)
        const batch = C.parSequence([limit(task), limit(task), limit(task)])
        yield* C.parSequence([batch, batch])
      })
      await runWithTestClock(program, 100)
      expect(max()).toBe(2)
    })
  })
})

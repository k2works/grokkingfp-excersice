/**
 * 第8章: Effect 型のテスト
 */

import { describe, it, expect, vi } from 'vitest'
import { Effect, Random, Result } from 'effect'
import * as Ch08 from '../src/ch08_io.js'
import { run, runWithTestClock } from './support.js'

const inRange = (value: number, min: number, max: number): void => {
  expect(Number.isInteger(value)).toBe(true)
  expect(value).toBeGreaterThanOrEqual(min)
  expect(value).toBeLessThanOrEqual(max)
}

/** 指定回数だけ失敗してから成功する Effect */
const failingTimes = (times: number) => {
  let attempts = 0
  const action = Effect.suspend(() => {
    attempts++
    return attempts <= times
      ? Effect.fail(`failure ${attempts}`)
      : Effect.succeed(attempts)
  })
  return { action, attempts: () => attempts }
}

describe('第8章: Effect 型', () => {
  describe('8.1 Effect の基本', () => {
    it('純粋な値を Effect にラップする', () => {
      expect(Effect.runSync(Ch08.succeedEffect(42))).toBe(42)
    })

    it('Effect は実行するまで副作用を起こさない', () => {
      const thunk = vi.fn(() => 1)
      const effect = Ch08.syncEffect(thunk)
      expect(thunk).not.toHaveBeenCalled()
      Effect.runSync(effect)
      Effect.runSync(effect)
      expect(thunk).toHaveBeenCalledTimes(2)
    })

    it('現在時刻は Clock から取得する', async () => {
      await expect(runWithTestClock(Ch08.getCurrentTime, 0)).resolves.toBe(0)
    })

    it('乱数は 0 以上 1 未満', () => {
      const value = Effect.runSync(Ch08.getRandomNumber)
      expect(value).toBeGreaterThanOrEqual(0)
      expect(value).toBeLessThan(1)
    })
  })

  describe('8.2 サイコロを振る例', () => {
    it('castTheDie は 1-6', () => {
      for (let i = 0; i < 100; i++) {
        inRange(Effect.runSync(Ch08.castTheDie), 1, 6)
        inRange(Ch08.castTheDieImpure(), 1, 6)
      }
    })

    it('シードを固定すると結果を再現できる', () => {
      const seeded = Ch08.castTheDieNTimes(10).pipe(Random.withSeed('seed'))
      expect(Effect.runSync(seeded)).toBe(Effect.runSync(seeded))
    })

    it('castTheDieTwice は 2-12', () => {
      inRange(Effect.runSync(Ch08.castTheDieTwice), 2, 12)
    })

    it('castTheDieNTimes は n 回分の合計', () => {
      expect(Effect.runSync(Ch08.castTheDieNTimes(0))).toBe(0)
      inRange(Effect.runSync(Ch08.castTheDieNTimes(3)), 3, 18)
    })
  })

  describe('8.3 Effect の合成', () => {
    it('mapEffect は成功値を変換する', () => {
      const effect = Ch08.mapEffect(Effect.succeed(5), (x) => x * 2)
      expect(Effect.runSync(effect)).toBe(10)
    })

    it('flatMapEffect は Effect を返す関数を適用する', () => {
      const effect = Ch08.flatMapEffect(Effect.succeed(5), (x) =>
        Effect.succeed(x + 1)
      )
      expect(Effect.runSync(effect)).toBe(6)
    })

    it('sequenceEffects は順番に実行する', () => {
      const log: number[] = []
      const step = (n: number) =>
        Effect.sync(() => {
          log.push(n)
          return n
        })
      const effect = Ch08.sequenceEffects([step(1), step(2), step(3)])
      expect(Effect.runSync(effect)).toEqual([1, 2, 3])
      expect(log).toEqual([1, 2, 3])
    })
  })

  describe('8.4 非同期処理', () => {
    it('delayedEffect は指定時間後に値を返す', async () => {
      await expect(
        runWithTestClock(Ch08.delayedEffect(1000, 'Hello'), 1000)
      ).resolves.toBe('Hello')
    })
  })

  describe('8.5 失敗する可能性のある Effect', () => {
    it('failEffect は型付きエラーで失敗する', () => {
      const result = Effect.runSync(Effect.result(Ch08.failEffect('error')))
      expect(result).toEqual(Result.fail('error'))
    })

    it('fromPromise は成功値を返す', async () => {
      await expect(
        run(Ch08.fromPromise(() => Promise.resolve(42), String))
      ).resolves.toBe(42)
    })

    it('fromPromise は reject をエラー値にする', async () => {
      const effect = Ch08.fromPromise(
        () => Promise.reject(new Error('boom')),
        (e) => (e as Error).message
      )
      await expect(run(Effect.flip(effect))).resolves.toBe('boom')
    })

    it('trySync は例外をエラー値にする', () => {
      const ok = Ch08.trySync(() => JSON.parse('1') as number, String)
      const ng = Ch08.trySync(() => JSON.parse('invalid') as number, String)
      expect(Effect.runSync(ok)).toBe(1)
      expect(Effect.runSync(Effect.flip(ng))).toContain('SyntaxError')
    })
  })

  describe('8.6 ミーティングスケジューリング', () => {
    const meeting = Ch08.createMeetingTime

    it('重複を判定する', () => {
      expect(Ch08.meetingsOverlap(meeting(9, 11), meeting(10, 12))).toBe(true)
      expect(Ch08.meetingsOverlap(meeting(9, 17), meeting(10, 11))).toBe(true)
      expect(Ch08.meetingsOverlap(meeting(9, 10), meeting(10, 11))).toBe(false)
    })

    it('空き時間を計算する', () => {
      expect(Ch08.possibleMeetings([meeting(9, 10)], 8, 11, 1)).toEqual([
        meeting(8, 9),
        meeting(10, 11),
      ])
      expect(Ch08.possibleMeetings([meeting(8, 17)], 8, 17, 1)).toEqual([])
    })

    it('参加者の予定を結合する', async () => {
      const meetings = await run(Ch08.scheduledMeetings(['Alice', 'Bob']))
      expect(meetings).toHaveLength(4)
    })

    it('存在しない参加者は CalendarNotFoundError になる', async () => {
      const error = await run(
        Effect.flip(Ch08.scheduledMeetings(['Alice', 'Carol']))
      )
      expect(error._tag).toBe('CalendarNotFoundError')
      expect(error.attendee).toBe('Carol')
    })

    it('catchTag でタグを指定して回復できる', async () => {
      const recovered = Ch08.calendarEntriesApi('Carol').pipe(
        Effect.catchTag('CalendarNotFoundError', () => Effect.succeed([]))
      )
      await expect(run(recovered)).resolves.toEqual([])
    })
  })

  describe('8.7 エラーからの回復', () => {
    it('orElseEffect は失敗時のみ代替を使う', () => {
      const alternative = () => Effect.succeed(0)
      expect(
        Effect.runSync(Ch08.orElseEffect(Effect.succeed(1), alternative))
      ).toBe(1)
      expect(
        Effect.runSync(Ch08.orElseEffect(Effect.fail('e'), alternative))
      ).toBe(0)
    })

    it('retry は成功するまで再試行する', async () => {
      const { action, attempts } = failingTimes(2)
      await expect(run(Ch08.retry(action, 3))).resolves.toBe(3)
      expect(attempts()).toBe(3)
    })

    it('retry は上限を超えると最後のエラーを返す', async () => {
      const { action, attempts } = failingTimes(10)
      await expect(run(Effect.flip(Ch08.retry(action, 2)))).resolves.toBe(
        'failure 3'
      )
      expect(attempts()).toBe(3)
    })

    it('retryWithDefault はデフォルト値を返す', async () => {
      const { action } = failingTimes(10)
      await expect(run(Ch08.retryWithDefault(action, 2, -1))).resolves.toBe(-1)
    })
  })

  describe('8.8 ユーティリティ', () => {
    it('consoleLog は実行するまで出力しない', () => {
      const spy = vi.spyOn(console, 'log').mockImplementation(() => {})
      const effect = Ch08.consoleLog('Hello')
      expect(spy).not.toHaveBeenCalled()
      Effect.runSync(effect)
      expect(spy).toHaveBeenCalledWith('Hello')
      spy.mockRestore()
    })

    it('chainAll は最後の結果を返す', () => {
      const effect = Ch08.chainAll(
        Effect.succeed(1),
        Effect.succeed(2),
        Effect.succeed(3)
      )
      expect(Effect.runSync(effect)).toBe(3)
    })

    it('printAndReturn は出力して同じ値を返す', () => {
      const spy = vi.spyOn(console, 'log').mockImplementation(() => {})
      expect(Effect.runSync(Ch08.printAndReturn('Hi'))).toBe('Hi')
      expect(spy).toHaveBeenCalledWith('Hi')
      spy.mockRestore()
    })
  })

  describe('8.9 メモ化', () => {
    it('最初の結果を再利用する', () => {
      let count = 0
      const program = Effect.gen(function* () {
        const cached = yield* Ch08.memoize(Effect.sync(() => ++count))
        return [yield* cached, yield* cached]
      })
      expect(Effect.runSync(program)).toEqual([1, 1])
      expect(count).toBe(1)
    })
  })
})

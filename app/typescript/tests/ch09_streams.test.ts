/**
 * 第9章: ストリーム処理のテスト
 */

import { describe, it, expect } from 'vitest'
import { Effect, Option, Stream } from 'effect'
import * as S from '../src/ch09_streams.js'
import { run, runWithTestClock } from './support.js'

const collect = <A>(stream: Stream.Stream<A>): readonly A[] =>
  Effect.runSync(Stream.runCollect(stream))

const first = <A>(stream: Stream.Stream<A>, n: number): readonly A[] =>
  collect(S.take(stream, n))

const numbers = (...values: number[]) => S.fromArray(values)

describe('第9章: ストリーム処理', () => {
  describe('9.1 Stream の作成', () => {
    it('fromArray / singleton / empty', () => {
      expect(collect(numbers(1, 2, 3))).toEqual([1, 2, 3])
      expect(collect(S.singleton(42))).toEqual([42])
      expect(collect(S.empty)).toEqual([])
    })

    it('range は終端を含まず、rangeInclusive は含む', () => {
      expect(collect(S.range(1, 5))).toEqual([1, 2, 3, 4])
      expect(collect(S.range(1, 1))).toEqual([])
      expect(collect(S.rangeInclusive(1, 5))).toEqual([1, 2, 3, 4, 5])
    })
  })

  describe('9.2 無限ストリーム', () => {
    it('repeatValue', () => {
      expect(first(S.repeatValue(1), 5)).toEqual([1, 1, 1, 1, 1])
    })

    it('repeatEffect は要素ごとに Effect を実行する', () => {
      let i = 0
      const counting = S.repeatEffect(Effect.sync(() => i++))
      expect(first(counting, 3)).toEqual([0, 1, 2])
    })

    it('cycleArray', () => {
      expect(first(S.cycleArray([1, 2, 3]), 8)).toEqual([1, 2, 3, 1, 2, 3, 1, 2])
      expect(collect(S.cycleArray([]))).toEqual([])
    })

    it('iterate と naturals', () => {
      expect(first(S.iterate(1, (n) => n * 2), 5)).toEqual([1, 2, 4, 8, 16])
      expect(first(S.naturals, 5)).toEqual([0, 1, 2, 3, 4])
    })

    it('Stream は何度でも実行できる値である', () => {
      expect(first(S.naturals, 3)).toEqual(first(S.naturals, 3))
    })
  })

  describe('9.3 変換', () => {
    const list = numbers(1, 2, 3, 4, 5)

    it('take / drop', () => {
      expect(first(list, 3)).toEqual([1, 2, 3])
      expect(collect(S.drop(list, 2))).toEqual([3, 4, 5])
    })

    it('takeWhile / dropWhile', () => {
      expect(collect(S.takeWhile(list, (x) => x < 4))).toEqual([1, 2, 3])
      expect(collect(S.dropWhile(list, (x) => x < 3))).toEqual([3, 4, 5])
    })

    it('map / filter / flatMap', () => {
      expect(collect(S.mapStream(list, (x) => x * 2))).toEqual([2, 4, 6, 8, 10])
      expect(collect(S.filterStream(list, (x) => x % 2 === 0))).toEqual([2, 4])
      expect(
        collect(S.flatMapStream(numbers(1, 2), (x) => numbers(x, x * 10)))
      ).toEqual([1, 10, 2, 20])
    })

    it('無限ストリームを変換してから切り出せる', () => {
      const evenSquares = S.filterStream(
        S.mapStream(S.naturals, (n) => n * n),
        (n) => n % 2 === 0
      )
      expect(first(evenSquares, 3)).toEqual([0, 4, 16])
    })
  })

  describe('9.4 結合', () => {
    it('append', () => {
      expect(collect(S.append(numbers(1, 2), numbers(3, 4)))).toEqual([
        1, 2, 3, 4,
      ])
    })

    it('zipStream は短い方で終了する', () => {
      expect(
        collect(S.zipStream(S.naturals, S.fromArray(['a', 'b'])))
      ).toEqual([
        [0, 'a'],
        [1, 'b'],
      ])
    })

    it('zipWith', () => {
      expect(
        collect(S.zipWith(numbers(1, 2), numbers(10, 20), (a, b) => a + b))
      ).toEqual([11, 22])
    })

    it('zipWithIndex', () => {
      expect(collect(S.zipWithIndex(S.fromArray(['a', 'b'])))).toEqual([
        ['a', 0],
        ['b', 1],
      ])
    })
  })

  describe('9.5 ウィンドウ', () => {
    it('sliding', () => {
      expect(collect(S.sliding(numbers(1, 2, 3, 4, 5), 3))).toEqual([
        [1, 2, 3],
        [2, 3, 4],
        [3, 4, 5],
      ])
    })

    it('sliding は要素が足りなければ何も流さない', () => {
      expect(collect(S.sliding(numbers(1, 2), 3))).toEqual([])
    })

    it('chunk', () => {
      expect(collect(S.chunk(numbers(1, 2, 3, 4, 5, 6, 7), 3))).toEqual([
        [1, 2, 3],
        [4, 5, 6],
        [7],
      ])
    })
  })

  describe('9.6 ストリームの実行', () => {
    const list = numbers(1, 2, 3, 4, 5)

    it('foldStream / toArray', () => {
      expect(Effect.runSync(S.foldStream(list, 0, (a, x) => a + x))).toBe(15)
      expect(Effect.runSync(S.toArray(list))).toEqual([1, 2, 3, 4, 5])
    })

    it('head / last / find', () => {
      expect(Effect.runSync(S.head(list))).toEqual(Option.some(1))
      expect(Effect.runSync(S.head(S.empty))).toEqual(Option.none())
      expect(Effect.runSync(S.last(list))).toEqual(Option.some(5))
      expect(Effect.runSync(S.find(S.naturals, (x) => x > 3))).toEqual(
        Option.some(4)
      )
    })
  })

  describe('9.7 トレンド検出', () => {
    it('trending / downtrending / isStable', () => {
      expect(S.trending([0.81, 0.82, 0.83])).toBe(true)
      expect(S.trending([0.81, 0.84, 0.83])).toBe(false)
      expect(S.trending([0.81])).toBe(false)
      expect(S.downtrending([0.83, 0.82, 0.81])).toBe(true)
      expect(S.downtrending([0.81, 0.84, 0.83])).toBe(false)
      expect(S.isStable([5, 5, 5])).toBe(true)
      expect(S.isStable([5, 5, 6])).toBe(false)
      expect(S.isStable([5])).toBe(false)
    })

    it('detectTrends', () => {
      const result = collect(S.detectTrends(numbers(1, 2, 3, 2), 3))
      expect(result.map((r) => r.trending)).toEqual([true, false])
    })
  })

  describe('9.8 サイコロストリーム', () => {
    it('dieStream は 1-6 を流し続ける', () => {
      const rolls = first(S.dieStream, 100)
      expect(rolls).toHaveLength(100)
      expect(rolls.every((r) => r >= 1 && r <= 6)).toBe(true)
    })

    it('dieUntil は目標の出目を含んで終了する', () => {
      const rolls = collect(S.dieUntil(6))
      expect(rolls.at(-1)).toBe(6)
      expect(rolls.slice(0, -1)).not.toContain(6)
    })

    it('dieUntilSum は合計が目標以上になった時点で終了する', () => {
      const rolls = collect(S.dieUntilSum(20))
      const total = rolls.reduce((a, b) => a + b, 0)
      expect(total).toBeGreaterThanOrEqual(20)
      expect(total - (rolls.at(-1) ?? 0)).toBeLessThan(20)
      expect(collect(S.dieUntilSum(0))).toEqual([])
    })
  })

  describe('9.9 時間を扱うストリーム', () => {
    it('interval は一定間隔で値を流す', async () => {
      const effect = Stream.runCollect(S.take(S.interval(1000), 3))
      await expect(runWithTestClock(effect, 3000)).resolves.toEqual([0, 1, 2])
    })

    it('zipLeft で流れる速度を制御する', async () => {
      const effect = Stream.runCollect(
        S.zipLeft(S.fromArray(['a', 'b', 'c']), S.interval(100))
      )
      await expect(runWithTestClock(effect, 400)).resolves.toEqual([
        'a',
        'b',
        'c',
      ])
    })

    it('実時間でも実行できる', async () => {
      await expect(
        run(Stream.runCollect(S.take(S.interval(1), 2)))
      ).resolves.toEqual([0, 1])
    })
  })

  describe('9.10 ユーティリティ', () => {
    const isEven = (x: number) => x % 2 === 0

    it('isEmpty / count', () => {
      expect(Effect.runSync(S.isEmpty(S.empty))).toBe(true)
      expect(Effect.runSync(S.isEmpty(numbers(1)))).toBe(false)
      expect(Effect.runSync(S.count(numbers(1, 2, 3)))).toBe(3)
    })

    it('forAll / exists', () => {
      expect(Effect.runSync(S.forAll(numbers(2, 4), isEven))).toBe(true)
      expect(Effect.runSync(S.forAll(S.naturals, isEven))).toBe(false)
      expect(Effect.runSync(S.exists(numbers(1, 3), isEven))).toBe(false)
      expect(Effect.runSync(S.exists(S.naturals, isEven))).toBe(true)
    })

    it('dedup は連続する重複を除去する', () => {
      expect(collect(S.dedup(numbers(1, 1, 2, 2, 3, 1, 1)))).toEqual([
        1, 2, 3, 1,
      ])
    })

    it('interleave', () => {
      expect(collect(S.interleave(numbers(1, 2, 3), numbers(10, 20)))).toEqual([
        1, 10, 2, 20, 3,
      ])
    })

    it('scan は途中経過を流す', () => {
      expect(collect(S.scan(numbers(1, 2, 3, 4), 0, (a, b) => a + b))).toEqual([
        0, 1, 3, 6, 10,
      ])
    })

    it('fibonacci / primes', () => {
      expect(first(S.fibonacci, 10)).toEqual([0, 1, 1, 2, 3, 5, 8, 13, 21, 34])
      expect(first(S.primes, 10)).toEqual([
        2, 3, 5, 7, 11, 13, 17, 19, 23, 29,
      ])
    })

    it('primes は 200 番目も正しい', () => {
      expect(first(S.primes, 200).at(-1)).toBe(1223)
    })
  })
})

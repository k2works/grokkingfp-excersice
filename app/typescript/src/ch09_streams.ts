/**
 * 第9章: ストリーム処理
 *
 * 遅延評価と無限シーケンスの処理を学びます。
 * Effect の Stream<A, E, R> は「0 個以上の A を順に生み出す計算の記述」です。
 * run 系の関数で Effect に変換して実行します。
 */

import { Array as Arr, Effect, Option, Stream, pipe } from 'effect'
import { castTheDie } from './ch08_io.js'

// =============================================================================
// 9.1 Stream の作成
// =============================================================================

/**
 * 配列から Stream を作成する。
 *
 * @example
 * Effect.runSync(Stream.runCollect(fromArray([1, 2, 3]))) // => [1, 2, 3]
 */
export const fromArray = <A>(arr: readonly A[]): Stream.Stream<A> =>
  Stream.fromIterable(arr)

/** 単一の値から Stream を作成する。 */
export const singleton = <A>(value: A): Stream.Stream<A> =>
  Stream.succeed(value)

/** 空の Stream。 */
export const empty: Stream.Stream<never> = Stream.empty

/** 範囲を含む Stream（終端を含む）。 */
export const rangeInclusive = (
  start: number,
  end: number
): Stream.Stream<number> => Stream.range(start, end)

/**
 * 範囲を含む Stream（終端を含まない）。
 * Stream.range は終端を含むので 1 引く。
 *
 * @example
 * range(1, 5) // 1, 2, 3, 4
 */
export const range = (start: number, end: number): Stream.Stream<number> =>
  rangeInclusive(start, end - 1)

// =============================================================================
// 9.2 無限ストリーム
// =============================================================================

/** 値を無限に繰り返す。 */
export const repeatValue = <A>(value: A): Stream.Stream<A> =>
  Stream.forever(Stream.succeed(value))

/** Effect を無限に繰り返し実行し、結果を流す。 */
export const repeatEffect = <A, E>(
  effect: Effect.Effect<A, E>
): Stream.Stream<A, E> => Stream.fromEffectRepeat(effect)

/** 配列を無限に繰り返す。 */
export const cycleArray = <A>(arr: readonly A[]): Stream.Stream<A> =>
  arr.length === 0 ? Stream.empty : Stream.forever(fromArray(arr))

/**
 * 初期値と生成関数から無限ストリームを作成する。
 *
 * @example
 * iterate(1, n => n * 2) // 1, 2, 4, 8, 16, ...
 */
export const iterate = <A>(initial: A, fn: (a: A) => A): Stream.Stream<A> =>
  Stream.iterate(initial, fn)

/** 自然数の無限ストリーム。 */
export const naturals: Stream.Stream<number> = Stream.iterate(0, (n) => n + 1)

// =============================================================================
// 9.3 ストリーム操作（変換）
// =============================================================================

/** 最初の n 要素を取得する。 */
export const take = <A, E>(
  stream: Stream.Stream<A, E>,
  n: number
): Stream.Stream<A, E> => stream.pipe(Stream.take(n))

/** 最初の n 要素をスキップする。 */
export const drop = <A, E>(
  stream: Stream.Stream<A, E>,
  n: number
): Stream.Stream<A, E> => stream.pipe(Stream.drop(n))

/** 条件を満たす間、要素を取得する。 */
export const takeWhile = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Stream.Stream<A, E> => stream.pipe(Stream.takeWhile((a) => predicate(a)))

/** 条件を満たす間、要素をスキップする。 */
export const dropWhile = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Stream.Stream<A, E> => stream.pipe(Stream.dropWhile((a) => predicate(a)))

/** 各要素を変換する（map）。 */
export const mapStream = <A, B, E>(
  stream: Stream.Stream<A, E>,
  fn: (a: A) => B
): Stream.Stream<B, E> => stream.pipe(Stream.map((a) => fn(a)))

/** 条件を満たす要素のみを取得する（filter）。 */
export const filterStream = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Stream.Stream<A, E> => stream.pipe(Stream.filter((a: A) => predicate(a)))

/** 各要素をストリームに展開して結合する（flatMap）。 */
export const flatMapStream = <A, B, E>(
  stream: Stream.Stream<A, E>,
  fn: (a: A) => Stream.Stream<B, E>
): Stream.Stream<B, E> => stream.pipe(Stream.flatMap((a) => fn(a)))

// =============================================================================
// 9.4 ストリームの結合
// =============================================================================

/** 2つのストリームを連結する。 */
export const append = <A, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<A, E>
): Stream.Stream<A, E> => first.pipe(Stream.concat(second))

/** 2つのストリームをペアにして結合する（短い方で終了）。 */
export const zipStream = <A, B, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<B, E>
): Stream.Stream<readonly [A, B], E> => first.pipe(Stream.zip(second))

/** 2つのストリームを関数で結合する。 */
export const zipWith = <A, B, C, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<B, E>,
  fn: (a: A, b: B) => C
): Stream.Stream<C, E> => first.pipe(Stream.zipWith(second, fn))

/** インデックス付きでストリームを走査する。 */
export const zipWithIndex = <A, E>(
  stream: Stream.Stream<A, E>
): Stream.Stream<readonly [A, number], E> => Stream.zipWithIndex(stream)

// =============================================================================
// 9.5 スライディングウィンドウ
// =============================================================================

/**
 * スライディングウィンドウを作成する。
 * 要素数がウィンドウサイズに満たないウィンドウは取り除く。
 *
 * @example
 * sliding(fromArray([1, 2, 3, 4]), 3) // [1, 2, 3], [2, 3, 4]
 */
export const sliding = <A, E>(
  stream: Stream.Stream<A, E>,
  windowSize: number
): Stream.Stream<readonly A[], E> =>
  stream.pipe(
    Stream.sliding(windowSize),
    Stream.filter((window) => window.length === windowSize)
  )

/** 指定サイズのチャンクに分割する。 */
export const chunk = <A, E>(
  stream: Stream.Stream<A, E>,
  size: number
): Stream.Stream<readonly A[], E> => stream.pipe(Stream.grouped(size))

// =============================================================================
// 9.6 ストリームの実行（Stream から Effect へ）
// =============================================================================

/** ストリームを畳み込む。 */
export const foldStream = <A, B, E>(
  stream: Stream.Stream<A, E>,
  initial: B,
  fn: (acc: B, a: A) => B
): Effect.Effect<B, E> =>
  stream.pipe(
    Stream.runFold(() => initial, fn)
  )

/** ストリームの全要素を配列に集める。 */
export const toArray = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<readonly A[], E> => Stream.runCollect(stream)

/** 最初の要素を取得する。 */
export const head = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<Option.Option<A>, E> => Stream.runHead(stream)

/** 最後の要素を取得する。無限ストリームには使用しないこと。 */
export const last = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<Option.Option<A>, E> => Stream.runLast(stream)

/** 条件を満たす最初の要素を取得する。 */
export const find = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<Option.Option<A>, E> =>
  head(filterStream(stream, predicate))

// =============================================================================
// 9.7 トレンド検出（為替レートの例）
// =============================================================================

/** 隣り合う要素のペアがすべて条件を満たすかを判定する。 */
const allAdjacent = (
  values: readonly number[],
  predicate: (previous: number, current: number) => boolean
): boolean =>
  pipe(Arr.zip(values, values.slice(1)), (pairs) =>
    pairs.every(([previous, current]) => predicate(previous, current))
  )

/**
 * 値のリストが上昇トレンドかどうかを判定する。
 *
 * @example
 * trending([0.81, 0.82, 0.83]) // => true
 * trending([0.81, 0.84, 0.83]) // => false
 */
export const trending = (rates: readonly number[]): boolean =>
  rates.length > 1 && allAdjacent(rates, (p, c) => c > p)

/** 値のリストが下降トレンドかどうかを判定する。 */
export const downtrending = (rates: readonly number[]): boolean =>
  rates.length > 1 && allAdjacent(rates, (p, c) => c < p)

/** 値のリストが安定している（全て同じ値）かどうかを判定する。 */
export const isStable = (values: readonly number[]): boolean =>
  values.length > 1 && allAdjacent(values, (p, c) => c === p)

/** スライディングウィンドウでトレンドを検出する。 */
export const detectTrends = <E>(
  rates: Stream.Stream<number, E>,
  windowSize: number
): Stream.Stream<
  { readonly window: readonly number[]; readonly trending: boolean },
  E
> =>
  sliding(rates, windowSize).pipe(
    Stream.map((window) => ({ window, trending: trending(window) }))
  )

// =============================================================================
// 9.8 サイコロストリーム
// =============================================================================

/** サイコロを振る無限ストリーム。 */
export const dieStream: Stream.Stream<number> = repeatEffect(castTheDie)

/** 指定した値が出るまで（その値を含む）サイコロを振る。 */
export const dieUntil = (target: number): Stream.Stream<number> =>
  dieStream.pipe(Stream.takeUntil((roll) => roll === target))

/** 出目の合計が指定値以上になるまでサイコロを振る。 */
export const dieUntilSum = (targetSum: number): Stream.Stream<number> =>
  targetSum <= 0
    ? Stream.empty
    : dieStream.pipe(
        Stream.mapAccum(
          () => 0,
          (sum: number, roll: number) =>
            [sum + roll, [{ roll, total: sum + roll }]] as const
        ),
        Stream.takeUntil(({ total }) => total >= targetSum),
        Stream.map(({ roll }) => roll)
      )

// =============================================================================
// 9.9 時間を扱うストリーム
// =============================================================================

/**
 * 指定間隔で 0, 1, 2, ... を生成するストリーム。
 * 時間は Clock サービスで管理されるので、TestClock でテストできる。
 */
export const interval = (ms: number): Stream.Stream<number> =>
  naturals.pipe(
    Stream.mapEffect((n) => Effect.sleep(ms).pipe(Effect.as(n)))
  )

/**
 * 2つのストリームを結合し、左側の値を返す。
 * 右側に interval を渡すと、左側の流れる速度を制御できる。
 */
export const zipLeft = <A, B, E>(
  left: Stream.Stream<A, E>,
  right: Stream.Stream<B, E>
): Stream.Stream<A, E> => left.pipe(Stream.zipLeft(right))

// =============================================================================
// 9.10 ストリームユーティリティ
// =============================================================================

/** ストリームが空かどうかを判定する。 */
export const isEmpty = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<boolean, E> =>
  head(stream).pipe(Effect.map(Option.isNone))

/** 要素数を数える。無限ストリームには使用しないこと。 */
export const count = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<number, E> => foldStream(stream, 0, (n) => n + 1)

/** いずれかの要素が条件を満たすかを判定する（見つかり次第終了）。 */
export const exists = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<boolean, E> =>
  find(stream, predicate).pipe(Effect.map(Option.isSome))

/** 全ての要素が条件を満たすかを判定する（反例が見つかり次第終了）。 */
export const forAll = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<boolean, E> =>
  exists(stream, (a) => !predicate(a)).pipe(Effect.map((found) => !found))

/** 連続する重複を除去する。 */
export const dedup = <A, E>(
  stream: Stream.Stream<A, E>
): Stream.Stream<A, E> => Stream.changes(stream)

/** 2つのストリームから交互に要素を取る。 */
export const interleave = <A, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<A, E>
): Stream.Stream<A, E> => first.pipe(Stream.interleave(second))

/**
 * 途中経過を流しながら畳み込む。
 *
 * @example
 * scan(fromArray([1, 2, 3, 4]), 0, (a, b) => a + b) // 0, 1, 3, 6, 10
 */
export const scan = <A, B, E>(
  stream: Stream.Stream<A, E>,
  initial: B,
  fn: (acc: B, a: A) => B
): Stream.Stream<B, E> =>
  stream.pipe(
    Stream.scan(() => initial, fn)
  )

/** フィボナッチ数列の無限ストリーム。 */
export const fibonacci: Stream.Stream<number> = Stream.iterate<readonly [number, number]>(
  [0, 1],
  ([a, b]) => [b, a + b]
).pipe(Stream.map(([a]) => a))

const isPrime = (n: number): boolean => {
  for (let divisor = 2; divisor * divisor <= n; divisor++) {
    if (n % divisor === 0) return false
  }
  return n > 1
}

/** 素数の無限ストリーム。 */
export const primes: Stream.Stream<number> = Stream.iterate(
  2,
  (n) => n + 1
).pipe(Stream.filter(isPrime))

/**
 * 第10章: 並行・並列処理
 *
 * Effect の Fiber、Ref、Semaphore を使った並行処理を学びます。
 * Fiber は Effect ランタイムが管理する軽量スレッドで、安全に中断できます。
 */

import {
  Array as Arr,
  Effect,
  Fiber,
  Option,
  Order,
  Ref,
  Schedule,
  Scope,
  Semaphore,
  Stream,
  pipe,
} from 'effect'
import { castTheDie } from './ch08_io.js'

// =============================================================================
// 10.1 Ref - アトミックな共有状態
// =============================================================================

/**
 * Ref を n 回並行に加算する。
 * Ref.update はアトミックなので、更新は失われない。
 *
 * @example
 * await Effect.runPromise(countConcurrently(100)) // => 100
 */
export const countConcurrently = (n: number): Effect.Effect<number> =>
  Effect.gen(function* () {
    const counter = yield* Ref.make(0)
    const increment = Effect.yieldNow.pipe(
      Effect.andThen(Ref.update(counter, (value) => value + 1))
    )
    yield* Effect.all(
      Array.from({ length: n }, () => increment),
      { concurrency: 'unbounded', discard: true }
    )
    return yield* Ref.get(counter)
  })

/**
 * Ref.modify は「戻り値」と「新しい状態」を同時に決める。
 * 戻り値の順は [戻り値, 新しい状態]。
 */
export const nextId = (counter: Ref.Ref<number>): Effect.Effect<string> =>
  Ref.modify(counter, (n) => [`id-${n}`, n + 1] as const)

// =============================================================================
// 10.2 並列実行
// =============================================================================

/**
 * 複数の Effect を並列実行して結果を配列で返す。
 * いずれかが失敗すると、残りの Fiber は自動的に中断される。
 */
export const parSequence = <A, E, R>(
  effects: readonly Effect.Effect<A, E, R>[]
): Effect.Effect<readonly A[], E, R> =>
  Effect.all(effects, { concurrency: 'unbounded' })

/** 各要素に Effect を返す関数を適用し、並列実行する。 */
export const parTraverse = <A, B, E, R>(
  items: readonly A[],
  f: (a: A) => Effect.Effect<B, E, R>
): Effect.Effect<readonly B[], E, R> =>
  Effect.forEach(items, (item) => f(item), { concurrency: 'unbounded' })

/**
 * 最初に「完了した」Effect の結果を返す（成功でも失敗でも）。
 * 負けた Fiber は中断される。
 */
export const race = <A, E>(
  effects: readonly Effect.Effect<A, E>[]
): Effect.Effect<A, E> => Effect.raceAllFirst(effects)

/**
 * 最初に「成功した」Effect の結果を返す。
 * 全て失敗した場合や空の場合は None。
 */
export const raceSuccess = <A, E>(
  effects: readonly Effect.Effect<A, E>[]
): Effect.Effect<Option.Option<A>> =>
  effects.length === 0
    ? Effect.succeed(Option.none())
    : Effect.option(Effect.raceAll(effects))

// =============================================================================
// 10.3 Fiber - 軽量スレッド
// =============================================================================

/**
 * 2つの Effect を別々の Fiber で実行し、両方の結果を待つ。
 */
export const forkAndJoin = <A, B, E>(
  first: Effect.Effect<A, E>,
  second: Effect.Effect<B, E>
): Effect.Effect<readonly [A, B], E> =>
  Effect.gen(function* () {
    const fiberA = yield* Effect.forkChild(first)
    const fiberB = yield* Effect.forkChild(second)
    const a = yield* Fiber.join(fiberA)
    const b = yield* Fiber.join(fiberB)
    return [a, b] as const
  })

/**
 * バックグラウンドで task を実行し、指定時間後に中断する。
 */
export const runFor = <A, E>(
  task: Effect.Effect<A, E>,
  ms: number
): Effect.Effect<void> =>
  Effect.gen(function* () {
    const fiber = yield* Effect.forkChild(task)
    yield* Effect.sleep(ms)
    yield* Fiber.interrupt(fiber)
  })

// =============================================================================
// 10.4 繰り返し
// =============================================================================

/** 指定回数だけ Effect を逐次実行する。 */
export const repeatTimes = <A, E>(
  effect: Effect.Effect<A, E>,
  n: number
): Effect.Effect<void, E> =>
  Effect.all(
    Array.from({ length: Math.max(n, 0) }, () => effect),
    { discard: true }
  )

/**
 * 指定間隔で Effect を繰り返し、指定回数分の結果を収集する。
 */
export const collectWithInterval = <A, E>(
  effect: Effect.Effect<A, E>,
  intervalMs: number,
  count: number
): Effect.Effect<readonly A[], E> =>
  Stream.fromEffectSchedule(effect, Schedule.spaced(intervalMs)).pipe(
    Stream.take(count),
    Stream.runCollect
  )

/**
 * 指定時間内、指定間隔で Effect を繰り返し、結果を収集する。
 * 時間切れになるとタイムアウトで繰り返しを中断する。
 */
export const collectForDuration = <A, E>(
  effect: Effect.Effect<A, E>,
  intervalMs: number,
  durationMs: number
): Effect.Effect<readonly A[], E> =>
  Effect.gen(function* () {
    const results = yield* Ref.make<readonly A[]>([])
    const step = effect.pipe(
      Effect.flatMap((a) => Ref.update(results, (all) => [...all, a]))
    )
    yield* step.pipe(
      Effect.repeat(Schedule.spaced(intervalMs)),
      Effect.timeoutOption(durationMs)
    )
    return yield* Ref.get(results)
  })

// =============================================================================
// 10.5 チェックインのリアルタイム集計
// =============================================================================

/** 都市を表す型 */
export interface City {
  readonly name: string
}

/** 都市の統計情報 */
export interface CityStats {
  readonly city: City
  readonly checkIns: number
}

export const createCity = (name: string): City => ({ name })

export const createCityStats = (city: City, checkIns: number): CityStats => ({
  city,
  checkIns,
})

const byCheckInsDescending: Order.Order<CityStats> = Order.flip(
  Order.mapInput(Order.Number, (stats: CityStats) => stats.checkIns)
)

/**
 * チェックイン数のマップからトップ N 都市を計算する（純粋関数）。
 */
export const topCities = (
  cityCheckIns: ReadonlyMap<string, number>,
  n: number
): readonly CityStats[] =>
  pipe(
    Array.from(cityCheckIns, ([name, checkIns]) =>
      createCityStats(createCity(name), checkIns)
    ),
    Arr.sort(byCheckInsDescending),
    Arr.take(n)
  )

/** チェックインを保存する。 */
export const storeCheckIn =
  (storedCheckIns: Ref.Ref<ReadonlyMap<string, number>>) =>
  (city: City): Effect.Effect<void> =>
    Ref.update(storedCheckIns, (map) =>
      new Map(map).set(city.name, (map.get(city.name) ?? 0) + 1)
    )

/** チェックイン数からランキングを更新する。 */
export const updateRanking = (
  storedCheckIns: Ref.Ref<ReadonlyMap<string, number>>,
  storedRanking: Ref.Ref<readonly CityStats[]>,
  topN: number
): Effect.Effect<void> =>
  Ref.get(storedCheckIns).pipe(
    Effect.flatMap((checkIns) =>
      Ref.set(storedRanking, topCities(checkIns, topN))
    )
  )

/** 実行中のチェックイン処理に対する操作 */
export interface ProcessingCheckIns {
  /** チェックインを受け付ける */
  readonly checkIn: (city: City) => Effect.Effect<void>
  /** 現在のランキングを取得 */
  readonly currentRanking: Effect.Effect<readonly CityStats[]>
  /** ランキング更新を停止 */
  readonly stop: Effect.Effect<void>
}

/**
 * ランキングをバックグラウンドで更新し続ける処理を開始する。
 * 更新用の Fiber は Scope に紐づくので、Scope を閉じると自動で停止する。
 *
 * @example
 * Effect.scoped(Effect.gen(function* () {
 *   const processing = yield* startProcessingCheckIns(3, 10)
 *   yield* processing.checkIn(createCity("Tokyo"))
 *   yield* Effect.sleep(20)
 *   return yield* processing.currentRanking
 * }))
 */
export const startProcessingCheckIns = (
  topN: number,
  intervalMs: number
): Effect.Effect<ProcessingCheckIns, never, Scope.Scope> =>
  Effect.gen(function* () {
    const checkIns = yield* Ref.make<ReadonlyMap<string, number>>(new Map())
    const ranking = yield* Ref.make<readonly CityStats[]>([])
    const updater = yield* updateRanking(checkIns, ranking, topN).pipe(
      Effect.repeat(Schedule.spaced(intervalMs)),
      Effect.forkScoped
    )
    return {
      checkIn: storeCheckIn(checkIns),
      currentRanking: Ref.get(ranking),
      stop: Fiber.interrupt(updater),
    }
  })

// =============================================================================
// 10.6 並列サイコロ
// =============================================================================

/** n 個のサイコロを並列に振る。 */
export const castDiceParallel = (
  n: number
): Effect.Effect<readonly number[]> =>
  parSequence(Array.from({ length: n }, () => castTheDie))

/** n 個のサイコロを並列に振って合計を返す。 */
export const castDiceParallelSum = (n: number): Effect.Effect<number> =>
  castDiceParallel(n).pipe(
    Effect.map(Arr.reduce(0, (acc, value) => acc + value))
  )

/** n 個のサイコロを並列に振り、結果を Ref に追記する。 */
export const castDiceAndStore = (
  storedCasts: Ref.Ref<readonly number[]>,
  n: number
): Effect.Effect<void> =>
  parSequence(
    Array.from({ length: n }, () =>
      castTheDie.pipe(
        Effect.flatMap((roll) =>
          Ref.update(storedCasts, (casts) => [...casts, roll])
        )
      )
    )
  ).pipe(Effect.asVoid)

// =============================================================================
// 10.7 タイムアウトと競争
// =============================================================================

/**
 * Effect にタイムアウトを設定する。
 * タイムアウトした場合は元の処理を中断して None を返す。
 */
export const timeout = <A, E>(
  effect: Effect.Effect<A, E>,
  ms: number
): Effect.Effect<Option.Option<A>, E> =>
  effect.pipe(Effect.timeoutOption(ms))

/** タイムアウト時はデフォルト値を返す。 */
export const timeoutWithDefault = <A, E>(
  effect: Effect.Effect<A, E>,
  ms: number,
  defaultValue: A
): Effect.Effect<A, E> =>
  timeout(effect, ms).pipe(Effect.map(Option.getOrElse(() => defaultValue)))

/** 2つの Effect を競争させ、先に完了した方の結果を返す。 */
export const raceTwo = <A, E>(
  first: Effect.Effect<A, E>,
  second: Effect.Effect<A, E>
): Effect.Effect<A, E> => Effect.raceFirst(first, second)

// =============================================================================
// 10.8 並列 Map/Reduce
// =============================================================================

/** 配列を並列に処理して結果を集約する。 */
export const parMapReduce = <A, B, E>(
  items: readonly A[],
  mapper: (a: A) => Effect.Effect<B, E>,
  initial: B,
  reducer: (acc: B, b: B) => B
): Effect.Effect<B, E> =>
  parTraverse(items, mapper).pipe(
    Effect.map((results) => results.reduce(reducer, initial))
  )

/** 非同期の述語で配列を並列にフィルタリングする（順序は保たれる）。 */
export const parFilter = <A, E>(
  items: readonly A[],
  predicate: (a: A) => Effect.Effect<boolean, E>
): Effect.Effect<readonly A[], E> =>
  parTraverse(items, (item) =>
    predicate(item).pipe(
      Effect.map((keep) => (keep ? Option.some(item) : Option.none()))
    )
  ).pipe(Effect.map(Arr.getSomes))

// =============================================================================
// 10.9 同時実行数の制限
// =============================================================================

/** 同時実行数を指定して並列実行する。 */
export const parSequenceN = <A, E>(
  effects: readonly Effect.Effect<A, E>[],
  concurrency: number
): Effect.Effect<readonly A[], E> => Effect.all(effects, { concurrency })

/**
 * Semaphore を使い、複数の呼び出し元で同時実行数の上限を共有する。
 */
export const makeLimiter = (
  permits: number
): Effect.Effect<
  <A, E, R>(effect: Effect.Effect<A, E, R>) => Effect.Effect<A, E, R>
> =>
  Semaphore.make(permits).pipe(
    Effect.map(
      (semaphore) =>
        <A, E, R>(effect: Effect.Effect<A, E, R>) =>
          semaphore.withPermits(1)(effect)
    )
  )

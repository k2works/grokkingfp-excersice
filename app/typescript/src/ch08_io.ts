/**
 * 第8章: Effect 型の導入
 *
 * 副作用を純粋な値として記述する方法を学びます。
 * Effect<A, E, R> は「環境 R を必要とし、E で失敗するか A で成功する計算の記述」です。
 * 同期・非同期・失敗の可能性は、すべてこの 1 つの型で表現します。
 */

import { Array as Arr, Clock, Console, Data, Effect, Random } from 'effect'

// =============================================================================
// 8.1 Effect の基本
// =============================================================================

/**
 * 純粋な値を Effect にラップする。
 *
 * @example
 * Effect.runSync(succeedEffect(42)) // => 42
 */
export const succeedEffect = <A>(a: A): Effect.Effect<A> => Effect.succeed(a)

/**
 * 副作用のある同期処理を Effect にラップする。
 * 作成しただけでは thunk は実行されない。
 *
 * @example
 * const effect = syncEffect(() => process.pid)
 * Effect.runSync(effect) // ここで実行される
 */
export const syncEffect = <A>(thunk: () => A): Effect.Effect<A> =>
  Effect.sync(thunk)

/**
 * 現在時刻を取得する Effect。
 * Clock サービスから取得するので、テストでは時間を差し替えられる。
 */
export const getCurrentTime: Effect.Effect<number> = Clock.currentTimeMillis

/**
 * 0 以上 1 未満の乱数を生成する Effect。
 * Random サービスから取得するので、テストではシードを固定できる。
 */
export const getRandomNumber: Effect.Effect<number> = Random.next

// =============================================================================
// 8.2 サイコロを振る例
// =============================================================================

/**
 * 不純な関数（副作用あり）- 直接乱数を返す。
 */
export const castTheDieImpure = (): number => Math.floor(Math.random() * 6) + 1

/**
 * Effect を使った純粋な記述。
 * 作成時点では副作用は発生しない。
 *
 * @example
 * Effect.runSync(castTheDie) // => 1-6 のランダムな値
 * Effect.runSync(castTheDie.pipe(Random.withSeed("seed"))) // 再現可能
 */
export const castTheDie: Effect.Effect<number> = Random.nextIntBetween(1, 6)

/**
 * サイコロを2回振って合計を返す。
 * Effect.gen による合成の例。
 */
export const castTheDieTwice: Effect.Effect<number> = Effect.gen(function* () {
  const first = yield* castTheDie
  const second = yield* castTheDie
  return first + second
})

/**
 * サイコロを n 回振って合計を返す。
 */
export const castTheDieNTimes = (n: number): Effect.Effect<number> =>
  Effect.all(Array.from({ length: Math.max(n, 0) }, () => castTheDie)).pipe(
    Effect.map(Arr.reduce(0, (acc, value) => acc + value))
  )

// =============================================================================
// 8.3 Effect の合成
// =============================================================================

/**
 * Effect の成功値を変換する（map）。
 */
export const mapEffect = <A, B, E>(
  effect: Effect.Effect<A, E>,
  f: (a: A) => B
): Effect.Effect<B, E> => effect.pipe(Effect.map(f))

/**
 * Effect を返す関数を適用する（flatMap）。
 * エラー型は和（E | E2）になる。
 */
export const flatMapEffect = <A, B, E, E2>(
  effect: Effect.Effect<A, E>,
  f: (a: A) => Effect.Effect<B, E2>
): Effect.Effect<B, E | E2> => effect.pipe(Effect.flatMap(f))

/**
 * 複数の Effect を順番に実行して結果を配列で返す。
 * Effect.all はデフォルトで逐次実行する。
 *
 * @example
 * Effect.runSync(sequenceEffects([Effect.succeed(1), Effect.succeed(2)])) // => [1, 2]
 */
export const sequenceEffects = <A, E>(
  effects: readonly Effect.Effect<A, E>[]
): Effect.Effect<readonly A[], E> => Effect.all(effects)

// =============================================================================
// 8.4 非同期処理
// =============================================================================

/**
 * 指定ミリ秒後に値を返す Effect。
 * 型は同期の Effect と同じ。
 *
 * @example
 * await Effect.runPromise(delayedEffect(100, "Hello")) // 100ms 後に "Hello"
 */
export const delayedEffect = <A>(ms: number, value: A): Effect.Effect<A> =>
  Effect.succeed(value).pipe(Effect.delay(ms))

// =============================================================================
// 8.5 失敗する可能性のある Effect
// =============================================================================

/**
 * エラー値で失敗する Effect を作る。
 *
 * @example
 * Effect.runSync(Effect.result(failEffect("error"))) // => Result.fail("error")
 */
export const failEffect = <E>(error: E): Effect.Effect<never, E> =>
  Effect.fail(error)

/**
 * Promise を Effect に変換する。
 * reject された場合は型付きのエラーになる。
 *
 * @example
 * fromPromise(() => Promise.resolve(42), String)
 */
export const fromPromise = <A, E>(
  promise: () => Promise<A>,
  onRejected: (reason: unknown) => E
): Effect.Effect<A, E> =>
  Effect.tryPromise({ try: promise, catch: onRejected })

/**
 * 例外をスローする可能性のある同期処理を Effect にラップする。
 *
 * @example
 * trySync(() => JSON.parse("invalid"), String)
 */
export const trySync = <A, E>(
  thunk: () => A,
  onThrow: (error: unknown) => E
): Effect.Effect<A, E> => Effect.try({ try: thunk, catch: onThrow })

// =============================================================================
// 8.6 ミーティングスケジューリングの例
// =============================================================================

/** ミーティング時間を表すインターフェース */
export interface MeetingTime {
  readonly startHour: number
  readonly endHour: number
}

/** MeetingTime を作成する */
export const createMeetingTime = (
  startHour: number,
  endHour: number
): MeetingTime => ({ startHour, endHour })

/**
 * 2つのミーティングが重複しているかを判定する（純粋関数）。
 *
 * @example
 * meetingsOverlap({ startHour: 9, endHour: 10 }, { startHour: 10, endHour: 11 })
 * // => false (隣接しているが重複なし)
 */
export const meetingsOverlap = (
  meeting1: MeetingTime,
  meeting2: MeetingTime
): boolean =>
  meeting1.startHour < meeting2.endHour &&
  meeting2.startHour < meeting1.endHour

/**
 * 空き時間を計算する（純粋関数）。
 *
 * @example
 * possibleMeetings([createMeetingTime(9, 10)], 8, 11, 1)
 * // => [{ startHour: 8, endHour: 9 }, { startHour: 10, endHour: 11 }]
 */
export const possibleMeetings = (
  existingMeetings: readonly MeetingTime[],
  startHour: number,
  endHour: number,
  lengthHours: number
): readonly MeetingTime[] =>
  Array.from(
    { length: Math.max(endHour - lengthHours - startHour + 1, 0) },
    (_, i) => createMeetingTime(startHour + i, startHour + i + lengthHours)
  ).filter((slot) =>
    existingMeetings.every((meeting) => !meetingsOverlap(meeting, slot))
  )

/** カレンダーが見つからないことを表すエラー */
export class CalendarNotFoundError extends Data.TaggedError(
  'CalendarNotFoundError'
)<{ readonly attendee: string }> {}

const calendars: ReadonlyMap<string, readonly MeetingTime[]> = new Map([
  ['Alice', [createMeetingTime(9, 10), createMeetingTime(14, 15)]],
  ['Bob', [createMeetingTime(10, 11), createMeetingTime(15, 16)]],
])

/**
 * API からカレンダーエントリを取得する（シミュレーション）。
 */
export const calendarEntriesApi = (
  attendee: string
): Effect.Effect<readonly MeetingTime[], CalendarNotFoundError> =>
  Effect.suspend(() => {
    const entries = calendars.get(attendee)
    return entries === undefined
      ? Effect.fail(new CalendarNotFoundError({ attendee }))
      : Effect.succeed(entries)
  })

/**
 * 複数の参加者の予定を取得して結合する。
 *
 * @example
 * await Effect.runPromise(scheduledMeetings(["Alice", "Bob"]))
 */
export const scheduledMeetings = (
  attendees: readonly string[]
): Effect.Effect<readonly MeetingTime[], CalendarNotFoundError> =>
  Effect.forEach(attendees, calendarEntriesApi).pipe(
    Effect.map((entries) => entries.flat())
  )

// =============================================================================
// 8.7 エラーからの回復
// =============================================================================

/**
 * Effect が失敗した場合に代替を使用する。
 *
 * @example
 * orElseEffect(Effect.fail("error"), () => Effect.succeed(42))
 */
export const orElseEffect = <A, E, E2>(
  effect: Effect.Effect<A, E>,
  alternative: (error: E) => Effect.Effect<A, E2>
): Effect.Effect<A, E2> => effect.pipe(Effect.catch(alternative))

/**
 * リトライ関数。指定回数まで再試行する。
 *
 * @example
 * retry(unstableApi, 3) // 初回 + 最大3回の再試行
 */
export const retry = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number
): Effect.Effect<A, E> => action.pipe(Effect.retry({ times: maxRetries }))

/**
 * リトライしてもダメならデフォルト値を返す。
 * 戻り値のエラー型は never になる。
 */
export const retryWithDefault = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number,
  defaultValue: A
): Effect.Effect<A> =>
  retry(action, maxRetries).pipe(Effect.orElseSucceed(() => defaultValue))

// =============================================================================
// 8.8 Effect のユーティリティ
// =============================================================================

/**
 * 値をコンソールに出力する Effect。
 */
export const consoleLog = (message: string): Effect.Effect<void> =>
  Console.log(message)

/**
 * 複数の Effect を順番に実行し、最後の結果を返す。
 */
export const chainAll = <A>(
  first: Effect.Effect<A>,
  ...rest: readonly Effect.Effect<A>[]
): Effect.Effect<A> =>
  rest.reduce<Effect.Effect<A>>(
    (acc, effect) => acc.pipe(Effect.andThen(effect)),
    first
  )

/**
 * メッセージを出力して同じ値を返す Effect。デバッグ用。
 */
export const printAndReturn = (message: string): Effect.Effect<string> =>
  Effect.succeed(message).pipe(Effect.tap(Console.log))

// =============================================================================
// 8.9 メモ化
// =============================================================================

/**
 * Effect の結果をメモ化する。
 * 戻り値は「メモ化された Effect を作る Effect」。
 *
 * @example
 * Effect.gen(function* () {
 *   const cached = yield* memoize(castTheDie)
 *   const first = yield* cached
 *   const second = yield* cached // first と同じ値
 * })
 */
export const memoize = <A, E>(
  effect: Effect.Effect<A, E>
): Effect.Effect<Effect.Effect<A, E>> => Effect.cached(effect)

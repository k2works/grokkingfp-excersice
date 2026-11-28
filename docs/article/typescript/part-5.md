# Part V: 並行処理

本章では、関数型プログラミングにおける並行処理を学びます。Effect の Ref による安全な共有状態管理、並列実行パターン、Fiber によるバックグラウンド処理、そして Scope、Schedule、Semaphore を使った制御方法を習得します。

---

## 第10章: 並行・並列処理

**ソースファイル**: `app/typescript/src/ch10_concurrent.ts`

### 10.1 並行処理の課題

従来の並行処理には多くの課題があります。

- デッドロック
- 競合状態（Race Condition）
- 共有状態の管理の複雑さ
- 不要になった処理の停止（キャンセル）の難しさ

JavaScript はシングルスレッドで動作しますが、`await` をまたぐ「読み取りと書き込み」の間には別の処理が割り込むため、競合状態は起こります。また、`Promise` は一度開始すると外から停止できません。`Promise.race` で負けた側の処理も、そのまま動き続けます。

Effect の `Effect<A, E, R>` は「処理の記述」であり、実行は Effect ランタイムが担当します。ランタイムは各処理を **Fiber** という軽量スレッドで実行するので、並行処理の開始、待機、中断を言語レベルの仕組みのように扱えます。そのため、Ref や Fiber を自作する必要はありません。

```plantuml
@startuml
!theme plain

rectangle "従来の並行処理の問題" as legacy {
  rectangle "問題" as problems {
    card "デッドロック"
    card "競合状態"
    card "可変状態の共有"
    card "キャンセルできない処理"
  }

  rectangle "Effect の解決策" as solutions {
    card "イミュータブルデータ"
    card "Ref（アトミック参照）"
    card "Fiber（中断可能な軽量スレッド）"
    card "Scope（寿命の管理）"
  }
}

problems --> solutions : Effect

@enduml
```

本章のコード例は、特に記載がない限り次のインポートを前提とします。`Effect.runPromise` は、記述した Effect を実際に実行する関数です。

```typescript
import { Effect, Fiber, Option, Ref, Schedule } from 'effect'
```

### 10.2 Ref - アトミックな共有状態

[Ref](https://effect.website/docs/v4/state-management/ref/) は、複数の Fiber から安全にアクセスできる参照です。操作はすべて Effect として表現されます。

```typescript
/**
 * Ref を n 回並行に加算する。
 * Ref.update はアトミックなので、更新は失われない。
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
```

```typescript
import { countConcurrently } from './ch10_concurrent.js'

await Effect.runPromise(countConcurrently(100)) // => 100
```

`Effect.yieldNow` はランタイムに制御を返し、他の Fiber が割り込めるようにします。割り込みがあっても、`Ref.update` は「読み取り、計算、書き込み」を 1 つの操作として行うので、更新は失われません。

`Effect.gen` の中では、`yield*` で Effect の結果を取り出します。`async/await` に似た書き方で、Effect を順番に合成できます。

```plantuml
@startuml
!theme plain

rectangle "Ref の操作" {
  card "Ref.make(0)" as create
  card "Ref.update(counter, n => n + 1)" as update
  card "Ref.get(counter)" as get

  create --> update : 作成
  update --> get : 更新
}

note bottom of update
  update はアトミック
  他の Fiber と競合しない
end note

@enduml
```

#### Ref.modify - 戻り値と新しい状態を同時に決める

「現在の値から ID を発行して、カウンターを進める」処理を `Ref.get` と `Ref.set` に分けると、その間に別の Fiber が割り込めます。`Ref.modify` を使うと 1 つのアトミックな操作になります。コールバックは `[戻り値, 新しい状態]` の順で返します。

```typescript
export const nextId = (counter: Ref.Ref<number>): Effect.Effect<string> =>
  Ref.modify(counter, (n) => [`id-${n}`, n + 1] as const)
```

```typescript
import { nextId } from './ch10_concurrent.js'

const program = Effect.gen(function* () {
  const counter = yield* Ref.make(1)
  const first = yield* nextId(counter)
  const second = yield* nextId(counter)
  return [first, second]
})

await Effect.runPromise(program) // => ['id-1', 'id-2']
```

#### Ref の主要な操作

| 操作 | 説明 |
|------|------|
| `Ref.make(initial)` | 初期値で Ref を作成 |
| `Ref.get(ref)` | 現在の値を取得 |
| `Ref.set(ref, value)` | 値を設定 |
| `Ref.update(ref, f)` | アトミックに更新 |
| `Ref.modify(ref, f)` | 更新して任意の結果を返す |
| `Ref.updateAndGet(ref, f)` | 更新後の値を返す |
| `Ref.getAndUpdate(ref, f)` | 更新前の値を返す |

`Ref.update` に渡す関数は同期的な純粋関数です。`Map` などを保持する場合は、既存の値を書き換えず、新しい値を作って返します。

### 10.3 並列実行

#### parSequence と parTraverse

Effect では、`Effect.all` や `Effect.forEach` の `concurrency` オプションで[並行実行](https://effect.website/docs/v4/concurrency/basic-concurrency/)を指定します。指定しなければ順次実行です。

```typescript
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
```

```typescript
import { parSequence, parTraverse } from './ch10_concurrent.js'

// 指定ミリ秒後に値を返す Effect
const after = <A>(ms: number, value: A) =>
  Effect.succeed(value).pipe(Effect.delay(ms))

// 順次実行の場合（合計 約 300 ミリ秒）
await Effect.runPromise(
  Effect.all([after(100, 1), after(100, 2), after(100, 3)])
) // => [1, 2, 3]

// 並列実行の場合（合計 約 100 ミリ秒）
await Effect.runPromise(
  parSequence([after(100, 1), after(100, 2), after(100, 3)])
) // => [1, 2, 3]

await Effect.runPromise(
  parTraverse([1, 2, 3], (n) => Effect.succeed(n * 2))
) // => [2, 4, 6]
```

結果の順序は、完了順ではなく入力の順序です。

`Promise.all` との大きな違いは失敗時の振る舞いです。`parSequence` では、どれか 1 つが失敗すると残りの Fiber が中断されます。結果が不要になった処理が、裏で動き続けることはありません。

```plantuml
@startuml
!theme plain

rectangle "順次実行と並列実行" {
  rectangle "順次実行" as seq {
    card "Effect1" as s1
    card "Effect2" as s2
    card "Effect3" as s3
    s1 --> s2
    s2 --> s3
  }

  rectangle "並列実行 (parSequence)" as par {
    card "Effect1" as p1
    card "Effect2" as p2
    card "Effect3" as p3
  }
}

note bottom of seq
  合計時間 = Effect1 + Effect2 + Effect3
end note

note bottom of par
  合計時間 ≈ max(Effect1, Effect2, Effect3)
  1 つが失敗すると残りは中断
end note

@enduml
```

#### race - 競争

競争には 2 つの意味があります。「最初に完了したもの」を採用するか、「最初に成功したもの」を採用するかです。どちらの場合も、負けた Fiber は中断されます。

```typescript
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
```

`Effect.option` は、成功を `Some` に、型付きのエラーを `None` に変換します。

```typescript
import { race, raceSuccess } from './ch10_concurrent.js'

const after = <A>(ms: number, value: A) =>
  Effect.succeed(value).pipe(Effect.delay(ms))

await Effect.runPromise(race([after(100, 'slow'), after(10, 'fast')])) // => 'fast'

const result = await Effect.runPromise(
  raceSuccess<string, string>([Effect.fail('early failure'), after(10, 'ok')])
)
// => Option.some('ok')
```

2 つの Effect を競争させる場合は `raceTwo` を使います。中身は `Effect.raceFirst` なので、先に「完了した」方の結果になります。

```typescript
/** 2つの Effect を競争させ、先に完了した方の結果を返す。 */
export const raceTwo = <A, E>(
  first: Effect.Effect<A, E>,
  second: Effect.Effect<A, E>
): Effect.Effect<A, E> => Effect.raceFirst(first, second)
```

### 10.4 Fiber - 軽量スレッド

[Fiber](https://effect.website/docs/v4/concurrency/fibers/) は、実行中の計算を表します。`Effect.forkChild` で子 Fiber を起動し、`Fiber.join` で結果を待ち、`Fiber.interrupt` で中断します。

```typescript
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
```

`forkAndJoin` は Fiber の基本操作を示すための例です。この実装は `first` から順に結果を待つので、`second` が先に失敗しても、その失敗が伝わるのは `first` の完了後です。単に両方の結果がほしく、失敗時にすぐ残りを中断したい場合は、`Effect.all` に `concurrency` を指定します。

```typescript
import { runFor } from './ch10_concurrent.js'

let ticks = 0
const ticker = Effect.sleep(10).pipe(
  Effect.andThen(Effect.sync(() => ticks++)),
  Effect.forever // 終わらない処理
)

// 約 55 ミリ秒後に ticker を中断する
await Effect.runPromise(runFor(ticker, 55))
// 仮想時間（TestClock）では ticks は 5 になる
// 実時間ではタイマーの精度により、これより少なくなることがある
```

終わらない処理に、キャンセルフラグを確認するコードを書く必要はありません。`Fiber.interrupt` は Fiber を中断し、後始末（ファイナライザー）の完了まで待ちます。なお、`Effect.promise` や `Effect.tryPromise` で包んだ外部の非同期処理を実際に止めるには、渡される `AbortSignal` をその処理に引き渡す必要があります。

`forkChild` で起動した Fiber は、親 Fiber の子になります。親が終了すると子も中断されるので、Fiber が残り続けることはありません。親より長い寿命を持たせたい場合は、10.6 節の `forkScoped` のように寿命を明示します。

```plantuml
@startuml
!theme plain

rectangle "Fiber のライフサイクル" {
  card "Effect.forkChild(effect)" as start
  card "バックグラウンド実行" as running
  card "Fiber.join で結果取得" as join
  card "Fiber.interrupt で中断" as cancel

  start --> running : 起動
  running --> join : 完了待機
  running --> cancel : 中断
}

note bottom of cancel
  ファイナライザーの
  完了まで待つ
end note

@enduml
```

### 10.5 繰り返しと Schedule

`repeatTimes` は、Effect を指定回数だけ順番に実行します。

```typescript
/** 指定回数だけ Effect を逐次実行する。 */
export const repeatTimes = <A, E>(
  effect: Effect.Effect<A, E>,
  n: number
): Effect.Effect<void, E> =>
  Effect.all(
    Array.from({ length: Math.max(n, 0) }, () => effect),
    { discard: true }
  )
```

間隔を空けた繰り返しには `Schedule` を使います。`Schedule` は「いつ、どのくらい繰り返すか」を値として表現したものです。`Schedule.spaced(100)` は、実行が終わってから 100 ミリ秒空けて繰り返します。

```typescript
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
```

どちらも最初の 1 回はすぐに実行します。`collectForDuration` は、時間切れで繰り返しが中断されても結果が残るように、途中経過を Ref に蓄積しています。

```typescript
import { collectWithInterval, collectForDuration } from './ch10_concurrent.js'

let n = 0
const next = Effect.sync(() => ++n)

await Effect.runPromise(collectWithInterval(next, 10, 3)) // => [1, 2, 3]

n = 0
// 0、100、200 ミリ秒の時点で実行し、250 ミリ秒で打ち切る
await Effect.runPromise(collectForDuration(next, 100, 250)) // => [1, 2, 3]
```

テストでは、実際に時間を待たず `TestClock` の仮想時間で検証します（[第 12 章](part-6.md)を参照）。

### 10.6 チェックインのリアルタイム集計

より実践的な例として、都市へのチェックインをリアルタイムで集計する処理を見てみましょう。

```typescript
/** 都市を表す型 */
export interface City {
  readonly name: string
}

/** 都市の統計情報 */
export interface CityStats {
  readonly city: City
  readonly checkIns: number
}
```

#### トップ N 都市の計算（純粋関数）

並び順は `Order` という値で表現します。`Order.mapInput` で比較対象を取り出し、`Order.flip` で降順にします。

```typescript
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
```

ここで `Arr` は、`effect` の `Array` モジュールを別名でインポートしたものです（`import { Array as Arr } from 'effect'`）。

```typescript
import { topCities } from './ch10_concurrent.js'

const checkIns = new Map([
  ['Tokyo', 100],
  ['Osaka', 50],
  ['Kyoto', 30],
  ['Yokohama', 80],
])

const top3 = topCities(checkIns, 3)
// => [
//   { city: { name: 'Tokyo' }, checkIns: 100 },
//   { city: { name: 'Yokohama' }, checkIns: 80 },
//   { city: { name: 'Osaka' }, checkIns: 50 }
// ]
```

#### チェックインの保存とランキング更新

共有状態は Ref に持たせます。

```typescript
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
```

```typescript
import { createCity, storeCheckIn, parTraverse } from './ch10_concurrent.js'

const program = Effect.gen(function* () {
  const checkIns = yield* Ref.make<ReadonlyMap<string, number>>(new Map())
  const tokyo = createCity('Tokyo')

  // 3 件を並列に保存しても、件数は失われない
  yield* parTraverse([tokyo, tokyo, tokyo], storeCheckIn(checkIns))

  const map = yield* Ref.get(checkIns)
  return map.get('Tokyo')
})

await Effect.runPromise(program) // => 3
```

#### Scope に紐づくバックグラウンド処理

ランキングは、バックグラウンドの Fiber で定期的に更新します。ここで重要なのは「この Fiber はいつまで動くのか」です。

[Scope](https://effect.website/docs/v4/resource-management/scope/) は、リソースや Fiber の寿命を表します。`Effect.forkScoped` で起動した Fiber は現在の Scope に紐づき、Scope が閉じると自動で中断されます。戻り値の型 `Effect<ProcessingCheckIns, never, Scope.Scope>` は、「この Effect の実行には Scope が必要」であることを示しています。

```typescript
/** 実行中のチェックイン処理に対する操作 */
export interface ProcessingCheckIns {
  /** チェックインを受け付ける */
  readonly checkIn: (city: City) => Effect.Effect<void>
  /** 現在のランキングを取得 */
  readonly currentRanking: Effect.Effect<readonly CityStats[]>
  /** ランキング更新を停止 */
  readonly stop: Effect.Effect<void>
}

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
```

呼び出し側は `Effect.scoped` で Scope の範囲を決めます。

```typescript
import { createCity, startProcessingCheckIns } from './ch10_concurrent.js'

const program = Effect.scoped(
  Effect.gen(function* () {
    const processing = yield* startProcessingCheckIns(3, 10)
    yield* processing.checkIn(createCity('Tokyo'))
    yield* Effect.sleep(30) // 更新を待つ
    return yield* processing.currentRanking
  })
) // Scope を抜けると、更新用の Fiber は自動で中断される

await Effect.runPromise(program)
// => [{ city: { name: 'Tokyo' }, checkIns: 1 }]
```

途中で失敗や中断が起きても Scope は閉じられるので、`stop` の呼び忘れで Fiber が残ることはありません。`stop` は、Scope を閉じる前に更新だけを止めたい場合に使います。

```plantuml
@startuml
!theme plain

rectangle "Effect.scoped" {
  rectangle "呼び出し側の処理" as caller {
    card "checkIn で記録"
    card "currentRanking で参照"
  }

  database "Ref (checkIns)" as checkins
  database "Ref (ranking)" as rankingRef

  rectangle "更新用 Fiber (forkScoped)" as updater {
    card "topCities で計算"
    card "Schedule.spaced で繰り返し"
  }
}

caller --> checkins : 更新
checkins --> updater : 読み取り
updater --> rankingRef : 書き込み
rankingRef --> caller : 参照

note bottom of updater
  Scope が閉じると
  自動で中断される
end note

@enduml
```

### 10.7 並列サイコロ

[第 8 章](part-4.md)の `castTheDie` は、サイコロを振る Effect です。記述にすぎないので、同じ値を何個も並べて並列実行できます。

```typescript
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
```

```typescript
import { castDiceParallel, castDiceParallelSum } from './ch10_concurrent.js'

await Effect.runPromise(castDiceParallel(5))
// 例: [3, 1, 6, 2, 4]（ランダム）

await Effect.runPromise(castDiceParallelSum(3))
// 例: 12（3 から 18 のランダム）
```

### 10.8 タイムアウト

`Effect.timeoutOption` は、時間内に完了すれば `Some`、時間切れなら `None` を返します。時間切れの場合、元の処理は中断されます。

```typescript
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
```

```typescript
import { timeout, timeoutWithDefault } from './ch10_concurrent.js'

const after = <A>(ms: number, value: A) =>
  Effect.succeed(value).pipe(Effect.delay(ms))

// タイムアウト前に完了
await Effect.runPromise(timeout(after(10, 42), 100)) // => Option.some(42)

// タイムアウト
await Effect.runPromise(timeout(after(100, 42), 10)) // => Option.none()

await Effect.runPromise(timeoutWithDefault(after(100, 42), 10, 0)) // => 0
```

### 10.9 並列 Map/Reduce

`parTraverse` を土台にすると、並列の集約やフィルタリングを簡単に定義できます。

```typescript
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
```

```typescript
import { parMapReduce, parFilter } from './ch10_concurrent.js'

await Effect.runPromise(
  parMapReduce(
    [1, 2, 3, 4, 5],
    (n) => Effect.succeed(n * 2),
    0,
    (a, b) => a + b
  )
) // => 30

await Effect.runPromise(
  parFilter([1, 2, 3, 4, 5], (n) => Effect.succeed(n % 2 === 0))
) // => [2, 4]
```

### 10.10 同時実行数の制限

`concurrency: 'unbounded'` は便利ですが、外部 API の呼び出しなどでは同時実行数を制限したい場合があります。1 回の一括実行を制限するだけなら、`concurrency` に数値を指定します。

```typescript
/** 同時実行数を指定して並列実行する。 */
export const parSequenceN = <A, E>(
  effects: readonly Effect.Effect<A, E>[],
  concurrency: number
): Effect.Effect<readonly A[], E> => Effect.all(effects, { concurrency })
```

複数の呼び出し元で 1 つの上限を共有したい場合は、[Semaphore](https://effect.website/docs/v4/concurrency/semaphore/) を使います。`withPermits(1)` は許可を 1 つ取得してから Effect を実行し、成功、失敗、中断のいずれの場合も許可を返却します。

```typescript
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
```

```typescript
import { makeLimiter, parSequence, parSequenceN } from './ch10_concurrent.js'

let running = 0
let max = 0
const task = Effect.suspend(() => {
  max = Math.max(max, ++running)
  return Effect.sleep(10).pipe(
    Effect.andThen(Effect.sync(() => {
      running--
    }))
  )
})

// 1 回の一括実行を 3 並列に制限
await Effect.runPromise(
  parSequenceN(Array.from({ length: 10 }, () => task), 3)
)
console.log(max) // => 3

max = 0
const program = Effect.gen(function* () {
  const limit = yield* makeLimiter(2)
  const batch = parSequence([limit(task), limit(task), limit(task)])
  yield* parSequence([batch, batch]) // 2 つのバッチで上限を共有
})

await Effect.runPromise(program)
console.log(max) // => 2
```

```plantuml
@startuml
!theme plain

rectangle "Semaphore による制限（許可数 2）" {
  card "呼び出し元 A" as a
  card "呼び出し元 B" as b
  card "Semaphore\n許可 x 2" as sem
  card "実行中のタスク\n（最大 2 つ）" as run

  a --> sem : withPermits(1)
  b --> sem : withPermits(1)
  sem --> run : 許可を取得
  run --> sem : 終了時に返却
}

@enduml
```

---

## まとめ

### Part V で学んだこと

```plantuml
@startuml
!theme plain

rectangle "Part V: 並行処理" {
  rectangle "第10章" as ch10 {
    card "Ref（共有状態）"
    card "Effect.all / forEach（並列実行）"
    card "Fiber（バックグラウンド実行と中断）"
    card "Scope / Schedule（寿命と繰り返し）"
    card "timeout / race"
    card "Semaphore（同時実行制限）"
  }
}

@enduml
```

### 主要コンポーネント

| コンポーネント | 用途 |
|----------------|------|
| `Ref` | アトミックに更新できる共有状態 |
| `Effect.all` / `Effect.forEach` | `concurrency` を指定した並列実行 |
| `Fiber` | 待機と中断ができる実行単位 |
| `Effect.forkChild` | 親 Fiber に紐づく子 Fiber を起動 |
| `Effect.forkScoped` | Scope に紐づく Fiber を起動 |
| `Scope` | Fiber やリソースの寿命を管理 |
| `Schedule` | 繰り返しの方針を値として表現 |
| `Effect.timeoutOption` | タイムアウトを `Option` で表現 |
| `Semaphore` | 同時実行数を制限 |

### キーポイント

1. **Ref**: 読み取りと書き込みを分けず、`update` や `modify` でアトミックに更新する
2. **並列実行**: `concurrency` オプションで指定し、失敗すると残りは自動で中断される
3. **Fiber**: バックグラウンドで実行し、後で結果を取得または中断する
4. **Scope**: Fiber の寿命を明示し、止め忘れを防ぐ
5. **Schedule**: ループを書かずに繰り返しを表現する
6. **Semaphore**: 同時実行数を制限して外部リソースを保護する

### 設計パターン

```plantuml
@startuml
!theme plain

rectangle "並行処理の設計パターン" {
  rectangle "パターン1: 並列集約" as p1 {
    card "複数の Effect を並列実行"
    card "結果を集約"
  }

  rectangle "パターン2: 共有状態" as p2 {
    card "Ref で状態を共有"
    card "複数の Fiber が更新"
  }

  rectangle "パターン3: バックグラウンド処理" as p3 {
    card "forkScoped で起動"
    card "制御を返す"
    card "Scope を閉じて停止"
  }
}

@enduml
```

### 次のステップ

Part VI では、以下のトピックを学びます。

- 実践的なアプリケーション構築
- サービスと Layer による依存性注入
- テスト戦略

---

## 演習問題

### 問題 1: Ref の基本

以下のプログラムを実装してください。カウンターを 0 から始めて、3 回インクリメントした結果を返します。

```typescript
declare const incrementThreeTimes: Effect.Effect<number>

// 期待される動作
await Effect.runPromise(incrementThreeTimes) // => 3
```

<details>
<summary>解答</summary>

```typescript
import { Effect, Ref } from 'effect'

const incrementThreeTimes: Effect.Effect<number> = Effect.gen(function* () {
  const counter = yield* Ref.make(0)
  yield* Ref.update(counter, (n) => n + 1)
  yield* Ref.update(counter, (n) => n + 1)
  yield* Ref.update(counter, (n) => n + 1)
  return yield* Ref.get(counter)
})
```

</details>

### 問題 2: 並列実行

以下のプログラムを実装してください。3 つの Effect を並列実行し、結果の合計を返します。

```typescript
declare const sumParallel: (
  first: Effect.Effect<number>,
  second: Effect.Effect<number>,
  third: Effect.Effect<number>
) => Effect.Effect<number>

// 期待される動作
await Effect.runPromise(
  sumParallel(Effect.succeed(1), Effect.succeed(2), Effect.succeed(3))
) // => 6
```

<details>
<summary>解答</summary>

```typescript
import { Effect } from 'effect'
import { parSequence } from './ch10_concurrent.js'

const sumParallel = (
  first: Effect.Effect<number>,
  second: Effect.Effect<number>,
  third: Effect.Effect<number>
): Effect.Effect<number> =>
  parSequence([first, second, third]).pipe(
    Effect.map((results) => results.reduce((a, b) => a + b, 0))
  )
```

</details>

### 問題 3: 時間を区切った実行

以下のプログラムを実装してください。指定時間が経過したら処理を停止し、それまでに蓄積された結果を返します。

```typescript
declare const collectFor: (
  durationMs: number
) => Effect.Effect<readonly number[]>

// 期待される動作
// 100 ミリ秒間、ランダムな数を収集
await Effect.runPromise(collectFor(100)) // => [ランダムな数, ...]
```

<details>
<summary>解答</summary>

```typescript
import { Effect, Random } from 'effect'
import { collectForDuration } from './ch10_concurrent.js'

const collectFor = (
  durationMs: number
): Effect.Effect<readonly number[]> =>
  collectForDuration(Random.next, 10, durationMs)
```

</details>

### 問題 4: 並行カウント

以下のプログラムを実装してください。複数の Effect を並行実行し、そのうち偶数を返した回数をカウントします。

```typescript
declare const countEvens: (
  tasks: readonly Effect.Effect<number>[]
) => Effect.Effect<number>

// 使用例
const tasks = Array.from({ length: 100 }, () => Random.nextIntBetween(0, 9))
await Effect.runPromise(countEvens(tasks)) // 約 50（ランダム）
```

<details>
<summary>解答</summary>

```typescript
import { Effect, Ref } from 'effect'
import { parTraverse } from './ch10_concurrent.js'

const countEvens = (
  tasks: readonly Effect.Effect<number>[]
): Effect.Effect<number> =>
  Effect.gen(function* () {
    const counter = yield* Ref.make(0)

    yield* parTraverse(tasks, (task) =>
      task.pipe(
        Effect.flatMap((n) =>
          n % 2 === 0 ? Ref.update(counter, (c) => c + 1) : Effect.void
        )
      )
    )

    return yield* Ref.get(counter)
  })
```

</details>

### 問題 5: 並行マップ更新

以下のプログラムを実装してください。複数の更新を並行して Map に適用し、最終的な Map を返します。

```typescript
interface Update {
  readonly key: string
  readonly value: number
}

declare const applyUpdates: (
  updates: readonly Update[]
) => Effect.Effect<ReadonlyMap<string, number>>

// 使用例
const updates = [
  { key: 'a', value: 1 },
  { key: 'b', value: 2 },
  { key: 'a', value: 3 }, // "a" を上書き
  { key: 'c', value: 4 },
]
await Effect.runPromise(applyUpdates(updates))
```

<details>
<summary>解答</summary>

```typescript
import { Effect, Ref } from 'effect'
import { parTraverse } from './ch10_concurrent.js'

interface Update {
  readonly key: string
  readonly value: number
}

const applyUpdates = (
  updates: readonly Update[]
): Effect.Effect<ReadonlyMap<string, number>> =>
  Effect.gen(function* () {
    const mapRef = yield* Ref.make<ReadonlyMap<string, number>>(new Map())

    yield* parTraverse(updates, (update) =>
      Ref.update(mapRef, (map) => new Map(map).set(update.key, update.value))
    )

    return yield* Ref.get(mapRef)
  })
```

注意: 並行実行では、同じキーへの複数の更新がある場合、最終的な値は実行順序に依存します。入力の順序で上書きされることを前提にしてはいけません。順序が重要な場合は順次実行します。

</details>

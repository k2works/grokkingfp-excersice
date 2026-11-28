# Part IV: Effect と Stream

本章では、関数型プログラミングにおける副作用の扱い方を学びます。[Effect](https://effect.website/) の `Effect` 型を使って副作用を純粋な値として記述し、`Stream` で無限のデータを扱う方法を習得します。

---

## 第8章: Effect 型の導入

### 8.1 副作用の問題

純粋関数は副作用を持ちません。しかし、実際のプログラムには副作用が必要です:

- ファイルの読み書き
- ネットワーク通信
- データベースアクセス
- 乱数生成
- 現在時刻の取得

```plantuml
@startuml
!theme plain

rectangle "副作用の問題" {
  rectangle "副作用を持つ関数" as impure {
    card "テストが困難"
    card "予測不可能"
    card "参照透過性がない"
  }

  rectangle "純粋関数" as pure {
    card "テストが容易"
    card "予測可能"
    card "参照透過性がある"
  }
}

note bottom
  どうすれば副作用を
  純粋な値のように扱えるか？
end note

@enduml
```

答えは、副作用を**実行する**代わりに、「何を実行するか」を**値として記述する**ことです。

### 8.2 Effect 型とは

[`Effect<A, E, R>`](https://effect.website/docs/v4/getting-started/the-effect-type) は「環境 `R` を必要とし、`E` で失敗するか `A` で成功する計算の**記述**」を表す型です。

| 型引数 | 意味 | 省略した場合 |
|--------|------|--------------|
| `A` | 成功値の型 | （省略不可） |
| `E` | 想定されるエラーの型 | `never`（型付きの失敗がない） |
| `R` | 実行に必要な依存（[サービス](https://effect.website/docs/v4/requirements-management/services)）の型 | `never`（依存がない） |

型引数の順序は、第7章の `Result<A, E>` と同じく成功値が先です。

同期か非同期か、失敗するかどうかで型を使い分ける必要はありません。すべて `Effect` という 1 つの型で表現します。

```plantuml
@startuml
!theme plain

rectangle "Effect の仕組み" {
  card "Effect.succeed / Effect.sync\nEffect.tryPromise など" as create
  card "Effect<A, E, R> 値" as effect
  card "Effect.runSync\nEffect.runPromise" as run
  card "副作用が実行される" as side

  create --> effect : 記述を作成
  effect --> run : 実行を指示
  run --> side : 実際に実行
}

note bottom of effect
  この時点では
  副作用は発生しない
end note

@enduml
```

[実行](https://effect.website/docs/v4/getting-started/running-effects)には主に次の関数を使います。

| 関数 | 用途 |
|------|------|
| `Effect.runSync` | 同期的に完了する Effect を実行して値を返す。非同期処理を含むと例外になる |
| `Effect.runPromise` | Effect を実行して `Promise` を返す。同期でも非同期でも使える |

どちらも、失敗した場合は例外（`runPromise` では reject）になります。実行関数はプログラムの境界（エントリポイントやテスト）で呼び出し、内部では Effect を合成することに専念します。

### 8.3 Effect の基本

**ソースファイル**: `app/typescript/src/ch08_io.ts`

[Effect の作成](https://effect.website/docs/v4/getting-started/creating-effects)から始めます。

```typescript
import { Array as Arr, Clock, Console, Data, Effect, Random } from 'effect'

// 純粋な値を Effect にラップする
const succeedEffect = <A>(a: A): Effect.Effect<A> => Effect.succeed(a)

Effect.runSync(succeedEffect(42)) // => 42

// 副作用のある同期処理を Effect にラップする
const syncEffect = <A>(thunk: () => A): Effect.Effect<A> =>
  Effect.sync(thunk)

const log = syncEffect(() => console.log("Hello"))
// この時点では何も出力されない
Effect.runSync(log) // "Hello" が出力される
Effect.runSync(log) // もう一度実行すれば、もう一度出力される
```

Effect は「結果」ではなく「手順書」なので、実行するたびに副作用が起こります。

#### 現在時刻と乱数

現在時刻と乱数は、Effect が標準で提供する `Clock` サービスと `Random` サービスから取得します。`Date.now()` や `Math.random()` を直接呼び出さないことで、テストでは時間や乱数を差し替えられます。

```typescript
// 現在時刻を取得する Effect
const getCurrentTime: Effect.Effect<number> = Clock.currentTimeMillis

// 0 以上 1 未満の乱数を生成する Effect
const getRandomNumber: Effect.Effect<number> = Random.next
```

どちらもサービスには既定の実装があるため、型引数 `R` は `never` のままです。

### 8.4 サイコロを振る例

```plantuml
@startuml
!theme plain

rectangle "不純な関数 vs Effect" {
  rectangle "不純な関数" as impure {
    card "castTheDieImpure()"
    card "呼び出すたびに異なる値"
    card "テストが困難"
  }

  rectangle "Effect を使った純粋な記述" as pure_effect {
    card "castTheDie: Effect<number>"
    card "実行まで値は確定しない"
    card "シードを固定して再現できる"
  }
}

impure --> pure_effect : Effect で記述

@enduml
```

```typescript
// 不純な関数（副作用あり）- 直接乱数を返す
const castTheDieImpure = (): number => Math.floor(Math.random() * 6) + 1

castTheDieImpure() // 呼び出すたびに 1-6 のどれか

// Effect を使った純粋な記述（両端の 1 と 6 を含む）
const castTheDie: Effect.Effect<number> = Random.nextIntBetween(1, 6)

// 実行して初めて値が決まる
Effect.runSync(castTheDie) // 1-6 のランダムな値
```

`Random.withSeed` を適用すると、同じシードに対して同じ乱数列が得られます。

```typescript
const seeded = castTheDie.pipe(Random.withSeed('seed'))

Effect.runSync(seeded) === Effect.runSync(seeded) // => true
```

### 8.5 Effect の合成

#### Effect.gen

[`Effect.gen`](https://effect.website/docs/v4/getting-started/using-generators) を使うと、第6章の `Option.gen` と同じ書き方で Effect を順番に合成できます。

```typescript
// サイコロを2回振って合計を返す
const castTheDieTwice: Effect.Effect<number> = Effect.gen(function* () {
  const first = yield* castTheDie
  const second = yield* castTheDie
  return first + second
})

// まだ実行されていない
const program = castTheDieTwice

// 実行
Effect.runSync(program) // 2-12 のランダムな値
```

```plantuml
@startuml
!theme plain

rectangle "Effect.gen による合成" {
  card "yield* castTheDie\n(first)" as cast1
  card "yield* castTheDie\n(second)" as cast2
  card "return first + second" as combine

  cast1 --> cast2 : 次に実行
  cast2 --> combine
}

note bottom
  上から順に書くだけで
  順序付けて合成される
end note

@enduml
```

#### map と flatMap

`map` は成功値を変換し、`flatMap` は成功値を使って次の Effect を作ります。`flatMap` で合成すると、エラー型は両方の和（`E | E2`）になります。起こりうるエラーが型に積み上がっていくわけです。

```typescript
const mapEffect = <A, B, E>(
  effect: Effect.Effect<A, E>,
  f: (a: A) => B
): Effect.Effect<B, E> => effect.pipe(Effect.map(f))

const flatMapEffect = <A, B, E, E2>(
  effect: Effect.Effect<A, E>,
  f: (a: A) => Effect.Effect<B, E2>
): Effect.Effect<B, E | E2> => effect.pipe(Effect.flatMap(f))
```

#### 複数の Effect をまとめる

`Effect.all` は Effect の配列を「配列を返す Effect」にまとめます。デフォルトでは**逐次実行**です（並行実行は Part V で扱います）。

```typescript
const sequenceEffects = <A, E>(
  effects: readonly Effect.Effect<A, E>[]
): Effect.Effect<readonly A[], E> => Effect.all(effects)

Effect.runSync(sequenceEffects([Effect.succeed(1), Effect.succeed(2)]))
// => [1, 2]

// サイコロを n 回振って合計を返す
const castTheDieNTimes = (n: number): Effect.Effect<number> =>
  Effect.all(Array.from({ length: Math.max(n, 0) }, () => castTheDie)).pipe(
    Effect.map(Arr.reduce(0, (acc, value) => acc + value))
  )

Effect.runSync(castTheDieNTimes(3)) // 3-18 のランダムな値
Effect.runSync(castTheDieNTimes(0)) // => 0
```

### 8.6 非同期処理

非同期の計算も、型は同期の場合と変わりません。

```typescript
// 指定ミリ秒後に値を返す Effect
const delayedEffect = <A>(ms: number, value: A): Effect.Effect<A> =>
  Effect.succeed(value).pipe(Effect.delay(ms))

await Effect.runPromise(delayedEffect(100, "Hello")) // 100ms 後に "Hello"
```

型には同期か非同期かが現れないため、非同期処理を含む可能性がある Effect は `Effect.runPromise` で実行します。

### 8.7 失敗する可能性のある Effect

Effect の 2 番目の型引数 `E` は、[想定されるエラー](https://effect.website/docs/v4/error-management/expected-errors)を表します。

```typescript
// エラー値で失敗する Effect を作る
const failEffect = <E>(error: E): Effect.Effect<never, E> =>
  Effect.fail(error)
```

`Effect.result` を使うと、成功と失敗の両方を第7章の `Result` として受け取れます。

```typescript
Effect.runSync(Effect.result(failEffect('error')))
// => Result.fail('error')
```

#### Promise と例外を取り込む

reject される `Promise` や例外をスローする関数は、境界で型付きのエラーに変換します。

```typescript
// Promise を Effect に変換する
const fromPromise = <A, E>(
  promise: () => Promise<A>,
  onRejected: (reason: unknown) => E
): Effect.Effect<A, E> =>
  Effect.tryPromise({ try: promise, catch: onRejected })

// 例外をスローする可能性のある同期処理を Effect にラップする
const trySync = <A, E>(
  thunk: () => A,
  onThrow: (error: unknown) => E
): Effect.Effect<A, E> => Effect.try({ try: thunk, catch: onThrow })

const parseJson = trySync(
  () => JSON.parse('{"a": 1}') as unknown,
  (e) => `Parse error: ${e}`
)
Effect.runSync(parseJson) // => { a: 1 }

const parseInvalid = trySync(
  () => JSON.parse('invalid') as unknown,
  (e) => `Parse error: ${e}`
)
// Effect.flip は成功とエラーを入れ替える（エラーの確認に便利）
Effect.runSync(Effect.flip(parseInvalid)) // "Parse error: SyntaxError: ..."
```

`Effect.sync` は「失敗しない処理」のためのものです。例外をスローする可能性がある処理には `Effect.try` を使います。

### 8.8 ミーティングスケジューリングの例

より実践的な例として、ミーティングのスケジューリングを見てみましょう。まず、副作用を含まないロジックは普通の純粋関数として書きます。

```typescript
interface MeetingTime {
  readonly startHour: number
  readonly endHour: number
}

const createMeetingTime = (
  startHour: number,
  endHour: number
): MeetingTime => ({ startHour, endHour })

// 2つのミーティングが重複しているかを判定する（純粋関数）
const meetingsOverlap = (
  meeting1: MeetingTime,
  meeting2: MeetingTime
): boolean =>
  meeting1.startHour < meeting2.endHour &&
  meeting2.startHour < meeting1.endHour
```

#### 空き時間の計算（純粋関数）

```typescript
const possibleMeetings = (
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

const existing = [createMeetingTime(9, 10), createMeetingTime(14, 15)]
possibleMeetings(existing, 8, 17, 1)
// => 8-9, 10-11, 11-12, 12-13, 13-14, 15-16, 16-17
```

#### 型付きエラーと API 呼び出し

エラーは文字列ではなく、`Data.TaggedError` で定義したクラスにします。`_tag` を持つので、どのエラーなのかを型で区別できます。

```typescript
// カレンダーが見つからないことを表すエラー
class CalendarNotFoundError extends Data.TaggedError(
  'CalendarNotFoundError'
)<{ readonly attendee: string }> {}

const calendars: ReadonlyMap<string, readonly MeetingTime[]> = new Map([
  ['Alice', [createMeetingTime(9, 10), createMeetingTime(14, 15)]],
  ['Bob', [createMeetingTime(10, 11), createMeetingTime(15, 16)]],
])

// API からカレンダーエントリを取得する（シミュレーション）
const calendarEntriesApi = (
  attendee: string
): Effect.Effect<readonly MeetingTime[], CalendarNotFoundError> =>
  Effect.suspend(() => {
    const entries = calendars.get(attendee)
    return entries === undefined
      ? Effect.fail(new CalendarNotFoundError({ attendee }))
      : Effect.succeed(entries)
  })
```

`Effect.suspend` は Effect の組み立てを実行時まで遅らせます。これにより、カレンダーの参照も実行のたびに行われます。

複数の参加者の予定は `Effect.forEach` で順番に取得します。どれか一つでも失敗すれば、全体がそのエラーで失敗します。

```typescript
const scheduledMeetings = (
  attendees: readonly string[]
): Effect.Effect<readonly MeetingTime[], CalendarNotFoundError> =>
  Effect.forEach(attendees, calendarEntriesApi).pipe(
    Effect.map((entries) => entries.flat())
  )

await Effect.runPromise(scheduledMeetings(['Alice', 'Bob'])) // 4 件の予定
```

### 8.9 エラーからの回復

[フォールバック](https://effect.website/docs/v4/error-management/fallback)も Effect の合成として記述します。

```typescript
// Effect が失敗した場合に代替を使用する
const orElseEffect = <A, E, E2>(
  effect: Effect.Effect<A, E>,
  alternative: (error: E) => Effect.Effect<A, E2>
): Effect.Effect<A, E2> => effect.pipe(Effect.catch(alternative))

await Effect.runPromise(
  orElseEffect(Effect.fail('no year'), () => Effect.succeed(2020))
) // => 2020
```

元のエラー型 `E` は戻り値の型から消え、代替側のエラー型 `E2` だけが残ります。

`Effect.catch` は型付きエラーをまとめて扱います。特定のエラーだけを扱いたい場合は、`Effect.catchTag` でタグを指定します。

```typescript
const recovered = calendarEntriesApi('Carol').pipe(
  Effect.catchTag('CalendarNotFoundError', () => Effect.succeed([]))
)

await Effect.runPromise(recovered) // => []
```

```plantuml
@startuml
!theme plain

rectangle "エラーからの回復" {
  card "メインの Effect<A, E>" as main
  card "代替の Effect<A, E2>" as fallback
  card "結果 Effect<A, E2>" as result

  main --> result : 成功時
  main --> fallback : E で失敗時
  fallback --> result
}

@enduml
```

#### リトライ戦略

[リトライ](https://effect.website/docs/v4/error-management/retrying)は、再帰関数を自分で書かなくても `Effect.retry` で記述できます。Effect が「手順書」だからこそ、同じ値を何度でも実行し直せます。

```typescript
// リトライ関数。指定回数まで再試行する（初回 + 最大 maxRetries 回）
const retry = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number
): Effect.Effect<A, E> => action.pipe(Effect.retry({ times: maxRetries }))

// リトライしてもダメならデフォルト値を返す
const retryWithDefault = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number,
  defaultValue: A
): Effect.Effect<A> =>
  retry(action, maxRetries).pipe(Effect.orElseSucceed(() => defaultValue))

// 使用例
await Effect.runPromise(
  retryWithDefault(calendarEntriesApi('Unknown'), 3, [])
) // => []
```

`retryWithDefault` の戻り値はエラー型が `never` です。型付きの失敗がすべて処理されたことが、型からわかります。なお、`Effect.retry` などが扱うのは型付きエラー `E` です。想定外の例外（defect）はこの仕組みの対象ではありません。

再試行の間隔や回数をより細かく制御したい場合は、`Schedule` を使います。

### 8.10 Effect のユーティリティ

```typescript
// 値をコンソールに出力する Effect
const consoleLog = (message: string): Effect.Effect<void> =>
  Console.log(message)

// 複数の Effect を順番に実行し、最後の結果を返す
const chainAll = <A>(
  first: Effect.Effect<A>,
  ...rest: readonly Effect.Effect<A>[]
): Effect.Effect<A> =>
  rest.reduce<Effect.Effect<A>>(
    (acc, effect) => acc.pipe(Effect.andThen(effect)),
    first
  )

// メッセージを出力して同じ値を返す Effect（デバッグ用）
const printAndReturn = (message: string): Effect.Effect<string> =>
  Effect.succeed(message).pipe(Effect.tap(Console.log))

Effect.runSync(
  chainAll(Effect.succeed(1), Effect.succeed(2), Effect.succeed(3))
) // => 3
```

`chainAll` は最初の引数を別に受け取るので、「少なくとも 1 つ必要」という条件を型で表現できます。実行時に例外をスローする必要はありません。`Effect.tap` は、成功値を変えずに追加の処理を実行します。

`Console` モジュールの詳細は[ログとコンソール出力](https://effect.website/docs/v4/observability/logging)も参照してください。

### 8.11 メモ化

`Effect.cached` を使うと、最初の実行結果をキャッシュできます（[キャッシュ](https://effect.website/docs/v4/caching/caching-effects)）。

```typescript
// 戻り値は「メモ化された Effect を作る Effect」
const memoize = <A, E>(
  effect: Effect.Effect<A, E>
): Effect.Effect<Effect.Effect<A, E>> => Effect.cached(effect)

let count = 0
const program = Effect.gen(function* () {
  const cached = yield* memoize(Effect.sync(() => ++count))
  return [yield* cached, yield* cached]
})

Effect.runSync(program) // => [1, 1]
```

戻り値が二重の Effect になっているのは、キャッシュ領域の確保も副作用だからです。外側の Effect を実行するとキャッシュを持つ Effect が作られ、内側の Effect を実行すると結果が（初回のみ計算されて）得られます。

### 8.12 時間のテスト

時間を `Clock` サービス経由で扱っていると、[`TestClock`](https://effect.website/docs/v4/testing/testclock) で仮想時間に差し替えられます。次のヘルパーは、Effect を Fiber（軽量スレッド）で起動し、時計を進めてから結果を待ちます。

**ソースファイル**: `app/typescript/tests/support.ts`

```typescript
import { Effect, Fiber } from 'effect'
import { TestClock } from 'effect/testing'

export const run = <A, E>(effect: Effect.Effect<A, E>): Promise<A> =>
  Effect.runPromise(effect)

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
```

`Effect.provide(TestClock.layer())` で、`Clock` の実装をテスト用に差し替えています。これにより、実際に 1 秒待つことなく遅延処理をテストできます。

```typescript
await runWithTestClock(delayedEffect(1000, 'Hello'), 1000) // => 'Hello'
await runWithTestClock(getCurrentTime, 0)                  // => 0
```

Fiber は Part V で詳しく扱います。

---

## 第9章: ストリーム処理

### 9.1 ストリームとは

**ストリーム**は、要素の（潜在的に無限の）シーケンスを表します。Effect の [`Stream<A, E, R>`](https://effect.website/docs/v4/stream/introduction) は「0 個以上の `A` を順に生み出す計算の**記述**」です。型引数の意味は `Effect<A, E, R>` と同じです。

```plantuml
@startuml
!theme plain

rectangle "Array vs Effect vs Stream" {
  rectangle "Array<A>" as array {
    card "全要素がメモリに存在"
    card "有限"
    card "即座に評価"
  }

  rectangle "Effect<A, E, R>" as effect {
    card "成功値は 1 つ"
    card "実行まで評価しない"
  }

  rectangle "Stream<A, E, R>" as stream {
    card "値は 0 個以上"
    card "無限も可能"
    card "要求に応じて生成（pull 型）"
  }
}

@enduml
```

JavaScript の Generator でも遅延シーケンスは作れますが、Stream には次の特徴があります。

- Generator オブジェクトは一度消費すると終わりですが、Stream は**何度でも実行できる値**です
- 要素の生成で Effect を実行でき、非同期処理や時間も同じように扱えます
- エラーが型 `E` に現れます

Stream の処理は 2 段階です。まず Stream を作って変換を重ね、最後に `Stream.run` 系の関数で Effect に変換して実行します。

```plantuml
@startuml
!theme plain

rectangle "Stream のパイプライン" {
  card "作成\nfromIterable, iterate ..." as source
  card "変換\nmap, filter, take ..." as transform
  card "実行\nrunCollect, runFold ..." as sink
  card "Effect.runSync\nEffect.runPromise" as run

  source --> transform : Stream
  transform --> sink : Stream
  sink --> run : Effect
}

@enduml
```

### 9.2 Stream の作成

**ソースファイル**: `app/typescript/src/ch09_streams.ts`

詳しくは [Stream の作成](https://effect.website/docs/v4/stream/creating)を参照してください。

```typescript
import { Array as Arr, Effect, Option, Stream, pipe } from 'effect'
import { castTheDie } from './ch08_io.js'

// 配列から Stream を作成
const fromArray = <A>(arr: readonly A[]): Stream.Stream<A> =>
  Stream.fromIterable(arr)

// 単一の値から Stream を作成
const singleton = <A>(value: A): Stream.Stream<A> =>
  Stream.succeed(value)

// 空の Stream
const empty: Stream.Stream<never> = Stream.empty

// 範囲を含む Stream（終端を含む）
const rangeInclusive = (
  start: number,
  end: number
): Stream.Stream<number> => Stream.range(start, end)

// 範囲を含む Stream（終端を含まない）
const range = (start: number, end: number): Stream.Stream<number> =>
  rangeInclusive(start, end - 1)

Effect.runSync(Stream.runCollect(fromArray([1, 2, 3]))) // => [1, 2, 3]
Effect.runSync(Stream.runCollect(range(1, 5)))          // => [1, 2, 3, 4]
```

`Stream.range` は**終端を含む**ことに注意してください。そのため、終端を含まない `range` では 1 を引いています。

以降の例では、結果を配列として確認するために次のヘルパーを使います。

```typescript
const collect = <A>(stream: Stream.Stream<A>): readonly A[] =>
  Effect.runSync(Stream.runCollect(stream))
```

### 9.3 無限ストリーム

```typescript
// 値を無限に繰り返す
const repeatValue = <A>(value: A): Stream.Stream<A> =>
  Stream.forever(Stream.succeed(value))

// Effect を無限に繰り返し実行し、結果を流す
const repeatEffect = <A, E>(
  effect: Effect.Effect<A, E>
): Stream.Stream<A, E> => Stream.fromEffectRepeat(effect)

// 配列を無限に繰り返す
const cycleArray = <A>(arr: readonly A[]): Stream.Stream<A> =>
  arr.length === 0 ? Stream.empty : Stream.forever(fromArray(arr))

// 初期値と生成関数から無限ストリームを作成する
const iterate = <A>(initial: A, fn: (a: A) => A): Stream.Stream<A> =>
  Stream.iterate(initial, fn)

// 自然数の無限ストリーム
const naturals: Stream.Stream<number> = Stream.iterate(0, (n) => n + 1)

collect(iterate(1, n => n * 2).pipe(Stream.take(5))) // => [1, 2, 4, 8, 16]
```

```plantuml
@startuml
!theme plain

rectangle "無限ストリーム" {
  card "cycleArray([1, 2, 3])" as stream
  card "1, 2, 3, 1, 2, 3, 1, 2, 3, ..." as infinite
  card "Stream.take(8)" as take
  card "[1, 2, 3, 1, 2, 3, 1, 2]" as result

  stream --> infinite
  infinite --> take
  take --> result
}

note bottom
  無限のストリームから
  必要な分だけ取得
end note

@enduml
```

無限ストリームは、`take` や `takeWhile` などで有限にするか、見つかり次第終了する操作で消費します。そのまま `runCollect` すると終了しません。

### 9.4 ストリームの変換

[Stream の操作](https://effect.website/docs/v4/stream/operations)は、どれも新しい Stream を返します。

| 操作 | 説明 | 本章の関数 |
|------|------|------------|
| `Stream.take(n)` | 最初の n 要素を取得 | `take(stream, n)` |
| `Stream.drop(n)` | 最初の n 要素をスキップ | `drop(stream, n)` |
| `Stream.takeWhile(p)` | 条件を満たす間取得 | `takeWhile(stream, p)` |
| `Stream.dropWhile(p)` | 条件を満たす間スキップ | `dropWhile(stream, p)` |
| `Stream.map(f)` | 各要素を変換 | `mapStream(stream, f)` |
| `Stream.filter(p)` | 条件を満たす要素のみ | `filterStream(stream, p)` |
| `Stream.flatMap(f)` | 各要素を Stream に展開して結合 | `flatMapStream(stream, f)` |

本章の関数は、これらを薄くラップしたものです。

```typescript
const take = <A, E>(
  stream: Stream.Stream<A, E>,
  n: number
): Stream.Stream<A, E> => stream.pipe(Stream.take(n))

const mapStream = <A, B, E>(
  stream: Stream.Stream<A, E>,
  fn: (a: A) => B
): Stream.Stream<B, E> => stream.pipe(Stream.map((a) => fn(a)))

const filterStream = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Stream.Stream<A, E> => stream.pipe(Stream.filter((a: A) => predicate(a)))

// 無限ストリームを変換してから切り出す
const evenSquares = filterStream(
  mapStream(naturals, (n) => n * n),
  (n) => n % 2 === 0
)

collect(take(evenSquares, 3)) // => [0, 4, 16]
collect(take(evenSquares, 3)) // => [0, 4, 16]（何度でも実行できる）
```

Stream は内部で要素をまとまり（チャンク）単位で処理することがあります。そのため、`map` などに渡す関数は純粋に保ち、副作用は `Stream.mapEffect` などで Effect として記述してください。

### 9.5 ストリームの実行

`run` 系の関数は Stream を [消費](https://effect.website/docs/v4/stream/consuming-streams)して Effect に変換します。

```typescript
// ストリームを畳み込む
const foldStream = <A, B, E>(
  stream: Stream.Stream<A, E>,
  initial: B,
  fn: (acc: B, a: A) => B
): Effect.Effect<B, E> =>
  stream.pipe(
    Stream.runFold(() => initial, fn)
  )

// 全要素を配列に集める
const toArray = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<readonly A[], E> => Stream.runCollect(stream)

// 最初の要素を取得する
const head = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<Option.Option<A>, E> => Stream.runHead(stream)

// 最後の要素を取得する。無限ストリームには使用しないこと
const last = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<Option.Option<A>, E> => Stream.runLast(stream)

// 条件を満たす最初の要素を取得する
const find = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<Option.Option<A>, E> =>
  head(filterStream(stream, predicate))

Effect.runSync(foldStream(range(1, 6), 0, (acc, x) => acc + x)) // => 15
Effect.runSync(find(naturals, (x) => x > 3))                    // => some(4)
Effect.runSync(head(empty))                                     // => none
```

`runFold` の初期値は、関数 `() => initial` の形で渡します。要素がないかもしれない `head` や `last` は、第6章の `Option` を返します。

### 9.6 ストリームの結合

```typescript
// 2つのストリームを連結する
const append = <A, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<A, E>
): Stream.Stream<A, E> => first.pipe(Stream.concat(second))

// 2つのストリームをペアにして結合する（短い方で終了）
const zipStream = <A, B, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<B, E>
): Stream.Stream<readonly [A, B], E> => first.pipe(Stream.zip(second))

// 2つのストリームを関数で結合する
const zipWith = <A, B, C, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<B, E>,
  fn: (a: A, b: B) => C
): Stream.Stream<C, E> => first.pipe(Stream.zipWith(second, fn))

// インデックス付きでストリームを走査する
const zipWithIndex = <A, E>(
  stream: Stream.Stream<A, E>
): Stream.Stream<readonly [A, number], E> => Stream.zipWithIndex(stream)

// 2つのストリームから交互に要素を取る
const interleave = <A, E>(
  first: Stream.Stream<A, E>,
  second: Stream.Stream<A, E>
): Stream.Stream<A, E> => first.pipe(Stream.interleave(second))

collect(zipStream(naturals, fromArray(['a', 'b'])))
// => [[0, 'a'], [1, 'b']]
collect(interleave(fromArray([1, 2, 3]), fromArray([10, 20])))
// => [1, 10, 2, 20, 3]
```

### 9.7 スライディングウィンドウ

`Stream.sliding` で連続する要素をグループ化できます。ただし、要素数がウィンドウサイズより少ないストリームでは、サイズに満たないウィンドウが流れます。本章では、それを `filter` で取り除いています。

```typescript
const sliding = <A, E>(
  stream: Stream.Stream<A, E>,
  windowSize: number
): Stream.Stream<readonly A[], E> =>
  stream.pipe(
    Stream.sliding(windowSize),
    Stream.filter((window) => window.length === windowSize)
  )

// 指定サイズのチャンクに分割する（重なりなし）
const chunk = <A, E>(
  stream: Stream.Stream<A, E>,
  size: number
): Stream.Stream<readonly A[], E> => stream.pipe(Stream.grouped(size))

collect(sliding(fromArray([1, 2, 3, 4, 5]), 3))
// => [[1, 2, 3], [2, 3, 4], [3, 4, 5]]
collect(sliding(fromArray([1, 2]), 3))
// => []
collect(chunk(fromArray([1, 2, 3, 4, 5, 6, 7]), 3))
// => [[1, 2, 3], [4, 5, 6], [7]]
```

```plantuml
@startuml
!theme plain

rectangle "sliding(3) の動作" {
  card "1, 2, 3, 4, 5" as input
  card "[1, 2, 3]" as w1
  card "[2, 3, 4]" as w2
  card "[3, 4, 5]" as w3

  input --> w1
  input --> w2
  input --> w3
}

@enduml
```

### 9.8 トレンド検出（為替レートの例）

為替レートを監視して、上昇トレンドを検出する例です。

#### トレンド判定（純粋関数）

判定ロジックは、Stream に依存しない純粋関数にします。「隣り合うペアがすべて条件を満たすか」という共通部分を `allAdjacent` に抽出しています。

```typescript
const allAdjacent = (
  values: readonly number[],
  predicate: (previous: number, current: number) => boolean
): boolean =>
  pipe(Arr.zip(values, values.slice(1)), (pairs) =>
    pairs.every(([previous, current]) => predicate(previous, current))
  )

// 上昇トレンドかどうか
const trending = (rates: readonly number[]): boolean =>
  rates.length > 1 && allAdjacent(rates, (p, c) => c > p)

// 下降トレンドかどうか
const downtrending = (rates: readonly number[]): boolean =>
  rates.length > 1 && allAdjacent(rates, (p, c) => c < p)

// 安定している（全て同じ値）かどうか
const isStable = (values: readonly number[]): boolean =>
  values.length > 1 && allAdjacent(values, (p, c) => c === p)

trending([0.81, 0.82, 0.83]) // => true（上昇トレンド）
trending([0.81, 0.84, 0.83]) // => false
```

#### スライディングウィンドウでトレンドを検出

純粋関数と Stream を組み合わせます。

```typescript
const detectTrends = <E>(
  rates: Stream.Stream<number, E>,
  windowSize: number
): Stream.Stream<
  { readonly window: readonly number[]; readonly trending: boolean },
  E
> =>
  sliding(rates, windowSize).pipe(
    Stream.map((window) => ({ window, trending: trending(window) }))
  )

const rates = fromArray([0.80, 0.81, 0.82, 0.83, 0.82])
collect(detectTrends(rates, 3))
// => [
//   { window: [0.80, 0.81, 0.82], trending: true },
//   { window: [0.81, 0.82, 0.83], trending: true },
//   { window: [0.82, 0.83, 0.82], trending: false }
// ]
```

`detectTrends` はエラー型 `E` をそのまま引き継ぎます。レートの取得元が失敗する可能性のある Stream（外部 API など）でも、同じ関数を使えます。

### 9.9 サイコロストリーム

第8章の `castTheDie` を `repeatEffect` に渡すだけで、サイコロを振り続ける無限ストリームになります。

```typescript
// サイコロを振る無限ストリーム
const dieStream: Stream.Stream<number> = repeatEffect(castTheDie)

// 指定した値が出るまで（その値を含む）サイコロを振る
const dieUntil = (target: number): Stream.Stream<number> =>
  dieStream.pipe(Stream.takeUntil((roll) => roll === target))

collect(take(dieStream, 5)) // 例: [3, 1, 6, 2, 4]（ランダム）
collect(dieUntil(6))        // 例: [3, 1, 5, 2, 6]（6 が出るまで）
```

`dieUntil` の引数は 1 から 6 の範囲で指定してください。範囲外の値は出ないため、ストリームが終了しません。

`takeWhile` が条件を満たさなくなった要素を含めないのに対して、`takeUntil` は条件を満たした要素まで含めて終了します。

出目の合計で終了させるには、途中の状態が必要です。`Stream.mapAccum` は状態を引き回しながら各要素を変換します。

```typescript
// 出目の合計が指定値以上になるまでサイコロを振る
const dieUntilSum = (targetSum: number): Stream.Stream<number> =>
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
```

`mapAccum` の関数は「次の状態」と「出力する要素の配列」の組を返します。初期状態は `() => 0` のように関数で渡します。可変変数を使わずに、合計を追跡できます。

### 9.10 時間を扱うストリーム

`Stream.mapEffect` で `Effect.sleep` を実行すると、一定間隔で値を流すストリームになります。

```typescript
// 指定間隔で 0, 1, 2, ... を生成する
const interval = (ms: number): Stream.Stream<number> =>
  naturals.pipe(
    Stream.mapEffect((n) => Effect.sleep(ms).pipe(Effect.as(n)))
  )

// 2つのストリームを結合し、左側の値を返す
const zipLeft = <A, B, E>(
  left: Stream.Stream<A, E>,
  right: Stream.Stream<B, E>
): Stream.Stream<A, E> => left.pipe(Stream.zipLeft(right))
```

`zipLeft` の右側に `interval` を渡すと、左側の値が流れる速度を制御できます。

```plantuml
@startuml
!theme plain

rectangle "zipLeft で速度を制御" {
  card "fromArray(['a', 'b', 'c'])" as left
  card "interval(100)\n100ms ごとに 0, 1, 2, ..." as right
  card "100ms ごとに\n'a', 'b', 'c'" as result

  left --> result : 値
  right --> result : タイミング
}

@enduml
```

`Effect.sleep` は `Clock` サービスを使うので、8.12 の `runWithTestClock` で待ち時間なしにテストできます。

```typescript
await runWithTestClock(Stream.runCollect(take(interval(1000), 3)), 3000)
// => [0, 1, 2]

await runWithTestClock(
  Stream.runCollect(zipLeft(fromArray(['a', 'b', 'c']), interval(100))),
  400
)
// => ['a', 'b', 'c']
```

### 9.11 ストリームユーティリティ

#### 判定と集計

```typescript
// ストリームが空かどうか
const isEmpty = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<boolean, E> =>
  head(stream).pipe(Effect.map(Option.isNone))

// 要素数を数える。無限ストリームには使用しないこと
const count = <A, E>(
  stream: Stream.Stream<A, E>
): Effect.Effect<number, E> => foldStream(stream, 0, (n) => n + 1)

// いずれかの要素が条件を満たすか（見つかり次第終了）
const exists = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<boolean, E> =>
  find(stream, predicate).pipe(Effect.map(Option.isSome))

// 全ての要素が条件を満たすか（反例が見つかり次第終了）
const forAll = <A, E>(
  stream: Stream.Stream<A, E>,
  predicate: (a: A) => boolean
): Effect.Effect<boolean, E> =>
  exists(stream, (a) => !predicate(a)).pipe(Effect.map((found) => !found))

Effect.runSync(exists(naturals, (x) => x % 2 === 0)) // => true
Effect.runSync(forAll(naturals, (x) => x % 2 === 0)) // => false
```

`exists` と `forAll` は、答えが確定する要素が見つかれば無限ストリームでも終了します。見つからなければ終了しません。

#### 重複除去と累積

```typescript
// 連続する重複を除去する
const dedup = <A, E>(
  stream: Stream.Stream<A, E>
): Stream.Stream<A, E> => Stream.changes(stream)

// 途中経過を流しながら畳み込む
const scan = <A, B, E>(
  stream: Stream.Stream<A, E>,
  initial: B,
  fn: (acc: B, a: A) => B
): Stream.Stream<B, E> =>
  stream.pipe(
    Stream.scan(() => initial, fn)
  )

collect(dedup(fromArray([1, 1, 2, 2, 3, 1, 1])))
// => [1, 2, 3, 1]
collect(scan(fromArray([1, 2, 3, 4]), 0, (a, b) => a + b))
// => [0, 1, 3, 6, 10]
```

#### フィボナッチ数列と素数

```typescript
// フィボナッチ数列の無限ストリーム
const fibonacci: Stream.Stream<number> = Stream.iterate<readonly [number, number]>(
  [0, 1],
  ([a, b]) => [b, a + b]
).pipe(Stream.map(([a]) => a))

const isPrime = (n: number): boolean => {
  for (let divisor = 2; divisor * divisor <= n; divisor++) {
    if (n % divisor === 0) return false
  }
  return n > 1
}

// 素数の無限ストリーム
const primes: Stream.Stream<number> = Stream.iterate(
  2,
  (n) => n + 1
).pipe(Stream.filter(isPrime))

collect(take(fibonacci, 10)) // => [0, 1, 1, 2, 3, 5, 8, 13, 21, 34]
collect(take(primes, 10))    // => [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
```

---

## まとめ

### Part IV で学んだこと

```plantuml
@startuml
!theme plain

rectangle "Part IV: Effect と Stream" {
  rectangle "第8章" as ch8 {
    card "Effect<A, E, R>"
    card "Effect.gen"
    card "型付きエラー"
    card "catch / retry"
    card "メモ化と TestClock"
  }

  rectangle "第9章" as ch9 {
    card "Stream<A, E, R>"
    card "無限ストリーム"
    card "take / filter / map"
    card "sliding / mapAccum"
    card "時間を扱うストリーム"
  }
}

ch8 --> ch9

@enduml
```

### 本シリーズで使う型の比較

| 型 | 値の数 | 失敗の表現 | 評価 |
|------|--------|------------|------|
| `Option<A>` | 0 または 1 | 値なし | 作成済みの値 |
| `Result<A, E>` | 成功 1 つ | `E` | 作成済みの値 |
| `Effect<A, E, R>` | 成功 1 つ | `E` | 実行するまで評価しない |
| `Stream<A, E, R>` | 0 個以上 | `E` | 実行するまで評価しない |

### キーポイント

1. **Effect**: 副作用を「記述」として扱い、実行を遅延させる
2. **1 つの型**: 同期・非同期・失敗の可能性を `Effect<A, E, R>` で統一的に扱う
3. **型付きエラー**: `Data.TaggedError` と `catchTag` でエラーを種類ごとに扱う
4. **retry / orElseSucceed**: 失敗時の戦略を Effect の合成として記述する
5. **サービス**: `Clock` や `Random` を経由することで、テスト時に差し替えられる
6. **Stream**: 何度でも実行できる遅延シーケンス。`run` 系の関数で Effect に変換する
7. **sliding**: 連続する要素をグループ化してパターンを検出する

### 次のステップ

Part V では、以下のトピックを学びます:

- Ref による共有状態の管理
- 並行・並列処理
- Fiber

---

## 演習問題

### 問題 1: Effect の基本

以下の関数を実装してください。

```typescript
const printAndReturn = (message: string): Effect.Effect<string> => ???

// 期待される動作
// Effect.runSync(printAndReturn("Hello")) は
// "Hello" をコンソールに出力し、"Hello" を返す
```

<details>
<summary>解答</summary>

```typescript
import { Console, Effect } from 'effect'

const printAndReturn = (message: string): Effect.Effect<string> =>
  Effect.succeed(message).pipe(Effect.tap(Console.log))
```

</details>

### 問題 2: Effect の合成

以下の関数を実装してください。2つの Effect を順番に実行し、結果を結合します。

```typescript
const combineEffects = <A, B, C, E, E2>(
  first: Effect.Effect<A, E>,
  second: Effect.Effect<B, E2>,
  f: (a: A, b: B) => C
): Effect.Effect<C, E | E2> => ???

// 期待される動作
const result = combineEffects(Effect.succeed(1), Effect.succeed(2), (a, b) => a + b)
Effect.runSync(result) // => 3
```

<details>
<summary>解答</summary>

```typescript
import { Effect } from 'effect'

const combineEffects = <A, B, C, E, E2>(
  first: Effect.Effect<A, E>,
  second: Effect.Effect<B, E2>,
  f: (a: A, b: B) => C
): Effect.Effect<C, E | E2> =>
  Effect.gen(function* () {
    const a = yield* first
    const b = yield* second
    return f(a, b)
  })
```

</details>

### 問題 3: リトライ

以下の関数を実装してください。指定回数リトライし、全部失敗したらデフォルト値を返します。

```typescript
const retryWithDefault = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number,
  defaultValue: A
): Effect.Effect<A> => ???
```

<details>
<summary>解答</summary>

```typescript
import { Effect } from 'effect'

const retryWithDefault = <A, E>(
  action: Effect.Effect<A, E>,
  maxRetries: number,
  defaultValue: A
): Effect.Effect<A> =>
  action.pipe(
    Effect.retry({ times: maxRetries }),
    Effect.orElseSucceed(() => defaultValue)
  )
```

</details>

### 問題 4: ストリーム操作

以下のストリームと値を作成してください。

```typescript
// 1. 1 から 10 までの偶数のストリーム
const evens: Stream.Stream<number> = ???

// 2. 無限に交互に true/false を返すストリーム
const alternating: Stream.Stream<boolean> = ???

// 3. 最初の 5 つの要素の合計を計算する Effect
const sum: Effect.Effect<number> = ???  // range(1, 100) を使う
```

<details>
<summary>解答</summary>

```typescript
// 1. 1 から 10 までの偶数
const evens: Stream.Stream<number> = filterStream(
  rangeInclusive(1, 10),
  (x) => x % 2 === 0
)

// 2. 無限に交互に true/false
const alternating: Stream.Stream<boolean> = cycleArray([true, false])

// 3. 最初の 5 つの要素の合計
const sum: Effect.Effect<number> = foldStream(
  take(range(1, 100), 5),
  0,
  (acc, x) => acc + x
)

Effect.runSync(sum) // => 15
```

</details>

### 問題 5: トレンド検出

以下の関数を実装してください。渡された値が全て同じかどうかを判定します。

```typescript
const isStable = (values: readonly number[]): boolean => ???

// 期待される動作
// isStable([5, 5, 5]) → true
// isStable([5, 5, 6]) → false
// isStable([5, 6, 5]) → false
// isStable([5])       → false（2つ未満は false）
```

<details>
<summary>解答</summary>

```typescript
const isStable = (values: readonly number[]): boolean =>
  values.length > 1 && values.every((v) => v === values[0])
```

</details>

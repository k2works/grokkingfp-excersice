# Part VI: 実践的なアプリケーション構築とテスト

本章では、これまで学んだ関数型プログラミングの概念を統合し、実践的なアプリケーションを構築します。Effect のサービスと Layer による依存性注入、Scope によるリソース管理を使います。また、差し替え可能な Layer、仮想時間、プロパティベーステストによるテスト戦略も学びます。

---

## 第11章: 実践的なアプリケーション構築

**ソースファイル**: `app/typescript/src/ch11_application.ts`

### 11.1 TravelGuide アプリケーション

旅行ガイドアプリケーションを例に、実践的な FP アプリケーションの構築方法を学びます。

アプリケーションを作るときは、次の 3 つが課題になります。

- 外部データソースへの依存を、どう差し替え可能にするか
- 取得したリソースを、どう確実に解放するか
- 一部の処理が失敗したとき、それをどう型と値で表現するか

`Effect<A, E, R>` の 3 つの型パラメータは、この課題に対応します。`A` は成功時の値、`E` は失敗の型、`R` は実行に必要なもの（サービスや Scope）です。

```plantuml
@startuml
!theme plain

package "TravelGuide Application" {
  rectangle "Model" {
    class Location {
      id: LocationId
      name: string
      population: number
    }

    class Attraction {
      name: string
      description: Option<string>
      location: Location
    }

    class TravelGuide {
      attraction: Attraction
      subjects: readonly string[]
      searchReport: SearchReport
    }
  }

  rectangle "アプリケーションロジック" {
    class "travelGuide / travelGuides" as logic
  }

  rectangle "Data Access" {
    interface "DataAccess\n(Context.Service)" as DataAccess
    class "testDataAccessLayer" as test
    class "cachedDataAccessLayer" as cached
  }

  logic ..> DataAccess : 要求する
  DataAccess <|.. test : 提供する
  DataAccess <|.. cached : 提供する
  cached ..> DataAccess : 下位の実装を要求する
}

@enduml
```

本章のコード例は、特に記載がない限り次のインポートを前提とします。

```typescript
import { Effect, Layer, Option, Result } from 'effect'
```

### 11.2 ドメインモデルの定義

#### Brand 型による型安全性

場所の ID も都市名も実体は文字列ですが、取り違えてはいけません。[Brand](https://effect.website/docs/v4/code-style/branded-types/) を使うと、同じ `string` を型の上で区別できます。

```typescript
/**
 * LocationId - 型安全な場所の識別子
 */
export type LocationId = string & Brand.Brand<'LocationId'>

export const LocationId = Brand.nominal<LocationId>()
```

`Brand.nominal` は検証を行わないコンストラクタです。実行時の値はただの文字列で、区別されるのは型検査のときだけです。

```typescript
import { LocationId } from './ch11_application.js'

LocationId('Q90') // 実行時の値は 'Q90'

// const id: LocationId = 'Q90' // コンパイルエラー: string は LocationId ではない
```

#### ドメインオブジェクト

```typescript
export interface Location {
  readonly id: LocationId
  readonly name: string
  readonly population: number
}

export interface Attraction {
  readonly name: string
  readonly description: Option.Option<string>
  readonly location: Location
}

export interface TravelGuide {
  readonly attraction: Attraction
  readonly subjects: readonly string[]
  readonly searchReport: SearchReport
}
```

このほかに `MusicArtist`、`Movie`、`Hotel` があり、それぞれに `createXxx` という関数を用意しています。値がないかもしれない項目は `Option` で表現します。

```typescript
import { createLocation, createAttraction } from './ch11_application.js'

// ロケーションの作成
const paris = createLocation('Q90', 'Paris', 2161000)

// アトラクションの作成
const eiffelTower = createAttraction(
  'Eiffel Tower',
  Option.some('Iconic iron lattice tower on the Champ de Mars'),
  paris
)
```

### 11.3 SearchReport と並び順

#### SearchReport - 可観測性のための構造

テスト可能性と可観測性を高めるため、`SearchReport` を導入します。「結果が空」の理由が、データがないためなのか、取得に失敗したためなのかを区別できます。

```typescript
export interface SearchReport {
  readonly attractionsSearched: number
  readonly artistsFound: number
  readonly moviesFound: number
  readonly errors: readonly string[]
}
```

```plantuml
@startuml
!theme plain

class TravelGuide {
  attraction: Attraction
  subjects: readonly string[]
  searchReport: SearchReport
}

class SearchReport {
  attractionsSearched: number
  artistsFound: number
  moviesFound: number
  errors: readonly string[]
}

TravelGuide --> SearchReport

note right of SearchReport
  検索の統計情報と
  エラー情報を保持
end note

@enduml
```

```typescript
import {
  createSearchReport,
  combineSearchReports,
  emptySearchReport,
} from './ch11_application.js'

// 空のレポート
emptySearchReport
// => { attractionsSearched: 0, artistsFound: 0, moviesFound: 0, errors: [] }

const report1 = createSearchReport(3, 2, 1, ['Error A'])
const report2 = createSearchReport(2, 1, 1, ['Error B'])

// レポートの合成
combineSearchReports(report1, report2)
// => { attractionsSearched: 5, artistsFound: 3, moviesFound: 2,
//      errors: ['Error A', 'Error B'] }
```

`combineSearchReports` は結合律を満たし、`emptySearchReport` が単位元になります（モノイド）。この性質は第 12 章でテストします。

#### アトラクションの並び順

並び順は文字列のユニオン型で指定し、`Order` に変換します。

```typescript
export type AttractionOrdering = 'ByName' | 'ByLocationPopulation'

export const attractionOrder = (
  ordering: AttractionOrdering
): Order.Order<Attraction> => {
  switch (ordering) {
    case 'ByName':
      return Order.mapInput(Order.String, (a: Attraction) => a.name)
    case 'ByLocationPopulation':
      return Order.flip(
        Order.mapInput(Order.Number, (a: Attraction) => a.location.population)
      )
  }
}
```

`ByName` は名前の昇順、`ByLocationPopulation` は所在地の人口の降順です。

### 11.4 DataAccess サービスと Layer

#### 型付きエラー

データソースの失敗は、`Data.TaggedError` で定義したエラー型で表現します。

```typescript
/** データソースへのアクセスが失敗したことを表すエラー */
export class DataAccessError extends Data.TaggedError('DataAccessError')<{
  readonly message: string
}> {}
```

`_tag` フィールドが付くので、複数のエラー型が混在しても `Effect.catchTag` で種類ごとに処理できます。エラー型は `Effect<A, E, R>` の `E` に現れます。

#### サービスの定義

外部データソースへのアクセスは、[サービス](https://effect.website/docs/v4/requirements-management/services/)として抽象化します。まず操作の形を定義します。

```typescript
export interface DataAccessShape {
  readonly findAttractions: (
    name: string,
    ordering: AttractionOrdering,
    limit: number
  ) => Effect.Effect<readonly Attraction[]>

  readonly findArtistsFromLocation: (
    locationId: LocationId,
    limit: number
  ) => Effect.Effect<readonly MusicArtist[], DataAccessError>

  readonly findMoviesAboutLocation: (
    locationId: LocationId,
    limit: number
  ) => Effect.Effect<readonly Movie[], DataAccessError>

  readonly findHotelsNearLocation: (
    locationId: LocationId,
    limit: number
  ) => Effect.Effect<readonly Hotel[], DataAccessError>
}
```

次に、`Context.Service` でサービスのキーを定義します。

```typescript
/**
 * DataAccess サービス。
 * 利用側は `yield* DataAccess` で実装を受け取り、
 * 実装は Layer として外から提供する。
 */
export class DataAccess extends Context.Service<DataAccess, DataAccessShape>()(
  'grokkingfp/DataAccess'
) {}
```

#### 依存を引数で渡さない

依存性注入の素朴な方法は、`travelGuide(dataAccess, name)` のように引数で渡すことです。しかしこの方法では、依存を直接使わない中間の関数も、引数を受け渡す必要があります。

サービスを使うと、必要な場所で `yield* DataAccess` と書くだけで実装を受け取れます。依存は引数ではなく、型パラメータ `R` に現れます。

```typescript
import { DataAccess, ByName } from './ch11_application.js'

const attractionNames = (
  query: string
): Effect.Effect<readonly string[], never, DataAccess> =>
  Effect.gen(function* () {
    const data = yield* DataAccess
    const attractions = yield* data.findAttractions(query, ByName, 10)
    return attractions.map((a) => a.name)
  })
```

`R` に `DataAccess` が残っている Effect は実行できません。実装の提供を忘れると、`Effect.runPromise` に渡した時点でコンパイルエラーになります。

#### Layer で実装を提供する

[Layer](https://effect.website/docs/v4/requirements-management/layers/) は「サービスの作り方」を表す値です。型は `Layer<提供するサービス, 構築時のエラー, 構築に必要なサービス>` です。固定の実装は `Layer.succeed` で Layer にできます。

```typescript
/** テスト用の実装を提供する Layer。 */
export const testDataAccessLayer = (
  config: TestDataConfig = {}
): Layer.Layer<DataAccess> =>
  Layer.succeed(DataAccess, createTestDataAccess(config))
```

プログラムの実行直前に、`Effect.provide` で Layer を渡します。

```typescript
import { sampleDataAccessLayer } from './ch11_application.js'

await Effect.runPromise(
  attractionNames('Tower').pipe(Effect.provide(sampleDataAccessLayer))
) // => ['Eiffel Tower']
```

```plantuml
@startuml
!theme plain

rectangle "定義" {
  card "attractionNames\nR = DataAccess" as program
}

rectangle "実装の提供" {
  card "Layer<DataAccess>" as layer
}

card "Effect.provide(layer)\nR = never" as provided
card "Effect.runPromise" as run

program --> provided
layer --> provided
provided --> run : 実行できる

@enduml
```

### 11.5 リソース管理

ファイルや接続のようなリソースは、使い終わったら必ず解放する必要があります。Effect では [Scope](https://effect.website/docs/v4/resource-management/scope/) がこの役割を担います。`try/finally` を自作した Resource 型は必要ありません。

```typescript
/**
 * Scope を使うリソースを作成する。
 * Scope が閉じるとき（成功・失敗・中断のいずれでも）release が実行される。
 */
export const makeResource = <A, E>(
  acquire: Effect.Effect<A, E>,
  release: (a: A) => Effect.Effect<void>
): Effect.Effect<A, E, Scope.Scope> => Effect.acquireRelease(acquire, release)

/** 取得、使用、解放を 1 つの式で書く。 */
export const bracket = <A, B, E, E2>(
  acquire: Effect.Effect<A, E>,
  use: (a: A) => Effect.Effect<B, E2>,
  release: (a: A) => Effect.Effect<void>
): Effect.Effect<B, E | E2> => Effect.acquireUseRelease(acquire, use, release)
```

`makeResource` が返すのは、型の `R` に `Scope.Scope` を持つ Effect です。`Effect.scoped` で範囲を区切ると、その範囲の終わりで解放されます。

```typescript
import { makeResource } from './ch11_application.js'

const log = (message: string) => Effect.sync(() => console.log(message))

const connection = (name: string) =>
  makeResource(
    log(`acquire ${name}`).pipe(Effect.as(name)),
    () => log(`release ${name}`)
  )

const program = Effect.scoped(
  Effect.gen(function* () {
    const a = yield* connection('a')
    const b = yield* connection('b')
    yield* log(`use ${a} and ${b}`)
  })
)

await Effect.runPromise(program)
// acquire a
// acquire b
// use a and b
// release b
// release a
```

複数のリソースは、取得と逆の順に解放されます。リソースを増やしても、入れ子は深くなりません。

使う範囲が 1 か所に決まっている場合は、`bracket` が簡潔です。使用中に失敗しても解放され、取得に失敗した場合は解放されません。

```typescript
import { bracket } from './ch11_application.js'

const result = await Effect.runPromise(
  bracket(
    Effect.succeed('resource'),
    (r) => Effect.succeed(`${r}-used`),
    () => Effect.void
  )
) // => 'resource-used'
```

```plantuml
@startuml
!theme plain

participant "プログラム" as app
participant "Scope" as scope
participant "外部リソース" as ext

app -> scope : Effect.scoped で開始
app -> ext : acquire
ext --> app : resource
app -> scope : release を登録
app -> app : resource を使用
app -> scope : 終了（成功・失敗・中断）
scope -> ext : 登録と逆の順に release

note over scope
  どの終わり方でも
  release が実行される
end note

@enduml
```

### 11.6 Ref ベースのキャッシュ

[第 10 章](part-5.md)の Ref を使って、キャッシュを実装します。

```typescript
export interface CacheRef<K, V> {
  readonly get: (key: K) => Effect.Effect<Option.Option<V>>
  readonly set: (key: K, value: V) => Effect.Effect<void>
  /** キャッシュになければ計算する。失敗した結果はキャッシュしない。 */
  readonly getOrCompute: <E, R>(
    key: K,
    compute: Effect.Effect<V, E, R>
  ) => Effect.Effect<V, E, R>
  readonly clear: Effect.Effect<void>
  readonly size: Effect.Effect<number>
}
```

中心となる `getOrCompute` は次のように実装しています。`makeCacheRef` 内の `ref` は `Ref<ReadonlyMap<K, V>>` です。

```typescript
    const getOrCompute = <E, R>(key: K, compute: Effect.Effect<V, E, R>) =>
      get(key).pipe(
        Effect.flatMap(
          Option.match({
            onNone: () => compute.pipe(Effect.tap((value) => set(key, value))),
            onSome: (value) => Effect.succeed(value),
          })
        )
      )
```

`Effect.tap` は成功した場合だけ実行されます。そのため、`compute` が失敗した場合は何も保存されず、次の呼び出しで再び計算します。一時的な通信エラーがキャッシュに残り続けることはありません。

```typescript
import { makeCacheRef } from './ch11_application.js'

let attempts = 0
// 1 回目は失敗し、2 回目以降は成功する
const flaky = Effect.suspend(() =>
  ++attempts === 1 ? Effect.fail('down') : Effect.succeed(attempts)
)

const program = Effect.gen(function* () {
  const cache = yield* makeCacheRef<string, number>()
  const first = yield* Effect.result(cache.getOrCompute('k', flaky))
  const second = yield* cache.getOrCompute('k', flaky) // 再計算される
  const third = yield* cache.getOrCompute('k', flaky) // キャッシュから
  return [Result.isFailure(first), second, third]
})

await Effect.runPromise(program) // => [true, 2, 2]
```

なお、Ref の個々の操作はアトミックですが、`getOrCompute` 全体はアトミックではありません。同じキーを複数の Fiber が同時に要求すると、それぞれが計算する可能性があります。同時の問い合わせも 1 回にまとめたい場合は、Effect の [Cache](https://effect.website/docs/v4/caching/cache/) モジュールを検討してください。

#### cachedDataAccess - Layer の積み重ね

`cachedDataAccess` は、`DataAccessShape` を受け取り、同じ形のキャッシュ付き実装を返します。キャッシュ（Ref）の作成は副作用なので、戻り値は `Effect<DataAccessShape>` です。

これを Layer にすると、「下位の DataAccess を要求し、キャッシュ付きの DataAccess を提供する」部品になります。

```typescript
/** 下位の DataAccess をキャッシュ付きに差し替える Layer。 */
export const cachedDataAccessLayer: Layer.Layer<DataAccess, never, DataAccess> =
  Layer.effect(DataAccess, Effect.flatMap(DataAccess, cachedDataAccess))
```

`Layer.provide` で下位の実装を接続します。アプリケーションロジックは何も変更する必要がありません。

```typescript
import {
  cachedDataAccessLayer,
  sampleDataAccessLayer,
  travelGuide,
} from './ch11_application.js'

const appLayer = cachedDataAccessLayer.pipe(
  Layer.provide(sampleDataAccessLayer)
)

const guide = travelGuide('Tower')

// 順次実行するので、2 回目の問い合わせはキャッシュから返る
await Effect.runPromise(
  Effect.all([guide, guide]).pipe(Effect.provide(appLayer))
)
```

```plantuml
@startuml
!theme plain

rectangle "Layer の合成" {
  card "travelGuide\nR = DataAccess" as app
  card "cachedDataAccessLayer\n(Ref のキャッシュ)" as cached
  card "sampleDataAccessLayer\n(下位の実装)" as base

  app --> cached : DataAccess を要求
  cached --> base : DataAccess を要求
}

@enduml
```

```plantuml
@startuml
!theme plain

start

:キャッシュキー生成;

:Ref からキャッシュを確認;

if (キャッシュにデータあり?) then (yes)
  :キャッシュからデータを返却;
else (no)
  :下位の DataAccess を呼び出し;
  if (成功?) then (yes)
    :結果をキャッシュに保存;
    :結果を返却;
  else (no)
    :エラーを返却（保存しない）;
  endif
endif

stop

@enduml
```

### 11.7 アプリケーションの組み立て

すべてのコンポーネントを組み合わせて、アプリケーションロジックを構築します。

#### 失敗してもガイドを作る

アーティストや映画の取得に失敗しても、ガイドは作成します。`Effect.result` は、失敗する可能性のある Effect を、`Result` を成功値として返す Effect に変換します。そのうえで `itemsAndErrors` が、結果の一覧とエラーメッセージに分けます。

```typescript
/** 失敗してもガイド作成を続けられるよう、結果とエラーに分ける。 */
const itemsAndErrors = <A>(
  result: Result.Result<readonly A[], DataAccessError>
): { readonly items: readonly A[]; readonly errors: readonly string[] } =>
  Result.match(result, {
    onSuccess: (items) => ({ items, errors: [] }),
    onFailure: (error) => ({ items: [], errors: [error.message] }),
  })

const guideFor = (
  attraction: Attraction,
  artistLimit: number,
  movieLimit: number
): Effect.Effect<TravelGuide, never, DataAccess> =>
  Effect.gen(function* () {
    const data = yield* DataAccess
    const locationId = attraction.location.id

    const [artistsResult, moviesResult] = yield* Effect.all(
      [
        Effect.result(data.findArtistsFromLocation(locationId, artistLimit)),
        Effect.result(data.findMoviesAboutLocation(locationId, movieLimit)),
      ],
      { concurrency: 'unbounded' }
    )
    const artists = itemsAndErrors(artistsResult)
    const movies = itemsAndErrors(moviesResult)

    return createTravelGuide(
      attraction,
      [...artists.items, ...movies.items].map((item) => item.name),
      createSearchReport(1, artists.items.length, movies.items.length, [
        ...artists.errors,
        ...movies.errors,
      ])
    )
  })
```

`guideFor` の型のエラー部分は `never` です。`DataAccessError` を処理し終えたことが、型で保証されています。`Effect.result` が先に適用されているので、片方が失敗しても、並列実行中のもう片方は中断されません。

#### travelGuide と travelGuides

```typescript
/** アトラクション名から TravelGuide を作成する。 */
export const travelGuide = (
  attractionName: string,
  artistLimit: number = 2,
  movieLimit: number = 2
): Effect.Effect<Option.Option<TravelGuide>, never, DataAccess> =>
  travelGuides(attractionName, 1, artistLimit, movieLimit).pipe(
    Effect.map(Arr.head)
  )

/** 複数のアトラクションの TravelGuide を並列に作成する。 */
export const travelGuides = (
  attractionName: string,
  limit: number = 3,
  artistLimit: number = 2,
  movieLimit: number = 2
): Effect.Effect<readonly TravelGuide[], never, DataAccess> =>
  Effect.gen(function* () {
    const data = yield* DataAccess
    const attractions = yield* data.findAttractions(
      attractionName,
      ByLocationPopulation,
      limit
    )
    return yield* Effect.forEach(
      attractions,
      (attraction) => guideFor(attraction, artistLimit, movieLimit),
      { concurrency: 'unbounded' }
    )
  })
```

```typescript
import {
  travelGuide,
  travelGuides,
  sampleDataAccessLayer,
} from './ch11_application.js'

const program = Effect.gen(function* () {
  const single = yield* travelGuide('Tower')
  const many = yield* travelGuides('e', 3)
  return { single, many }
})

const { single, many } = await Effect.runPromise(
  program.pipe(Effect.provide(sampleDataAccessLayer))
)

if (Option.isSome(single)) {
  console.log(single.value.attraction.name) // => 'Eiffel Tower'
  console.log(single.value.subjects)
  // => ['Édith Piaf', 'The Beatles', 'Midnight in Paris', 'Love Actually']
  console.log(single.value.searchReport)
  // => { attractionsSearched: 1, artistsFound: 2, moviesFound: 2, errors: [] }
}

console.log(many.map((g) => g.attraction.name))
// => ['Big Ben', 'Statue of Liberty', 'Eiffel Tower']
```

サンプルのスタブは、場所 ID に関係なく同じアーティストや映画を返します。そのため、エッフェル塔のガイドに The Beatles が含まれます。

このほかに、ホテル情報を追加する `travelGuideWithHotels` があります。戻り値の型は `Effect<Option<TravelGuideWithHotels>, never, DataAccess>` で、ホテルの取得に失敗した場合も `searchReport.errors` に記録します。

```plantuml
@startuml
!theme plain

rectangle "travelGuides の処理" {
  card "1. アトラクション検索" as step1
  card "2a. アーティスト検索\n(Effect.result)" as step2
  card "2b. 映画検索\n(Effect.result)" as step3
  card "3. TravelGuide 組み立て" as step4

  step1 --> step2 : location.id
  step1 --> step3 : location.id
  step2 --> step4 : Result
  step3 --> step4 : Result
}

note bottom
  アーティストと映画は並列に検索
  エラーは SearchReport に記録
end note

@enduml
```

---

## 第12章: テスト戦略

### 12.1 関数型プログラミングのテスト

純粋関数は、入力と出力を比較するだけでテストできます。副作用を持つ処理も、Effect では「依存はサービス、時間はランタイムの機能」として扱うので、テスト用の実装に差し替えられます。

```plantuml
@startuml
!theme plain

rectangle "テストの種類" {
  rectangle "単体テスト" as unit {
    card "純粋関数のテスト"
    card "高速・独立"
  }

  rectangle "プロパティベーステスト" as property {
    card "ランダム入力 (fast-check)"
    card "不変条件の検証"
  }

  rectangle "コンポーネント連携のテスト" as integration {
    card "テスト用 Layer"
    card "TestClock"
  }
}

unit --> property : 補完
property --> integration : 補完

@enduml
```

本シリーズのテストは vitest で書いています。Effect には vitest と統合する `@effect/vitest` パッケージもありますが、このプロジェクトで使用している vitest より新しいバージョンが必要なため、導入していません。代わりに、`app/typescript/tests/support.ts` に小さなヘルパーを用意しています。

```typescript
import { Effect, Fiber } from 'effect'
import { TestClock } from 'effect/testing'

export const run = <A, E>(effect: Effect.Effect<A, E>): Promise<A> =>
  Effect.runPromise(effect)
```

### 12.2 テスト用 Layer

**テストファイル**: `app/typescript/tests/ch11_application.test.ts`

`createTestDataAccess` は、指定したデータを返すスタブ実装を作ります。`testDataAccessLayer` は、それを Layer にしたものです。アプリケーションのコードは変更せず、提供する Layer だけを差し替えます。

```typescript
import { describe, it, expect } from 'vitest'
import { Effect, Option } from 'effect'
import * as App from '../src/ch11_application.js'
import { run } from './support.js'

const runWith = <A, E>(
  effect: Effect.Effect<A, E, App.DataAccess>,
  layer = App.sampleDataAccessLayer
): Promise<A> => run(effect.pipe(Effect.provide(layer)))

describe('TravelGuide', () => {
  it('取得件数の上限を指定できる', async () => {
    const guide = Option.getOrThrow(await runWith(App.travelGuide('Tower', 1, 0)))
    expect(guide.subjects).toEqual(['Édith Piaf'])
  })
})
```

#### エラーケースのテスト

`TestDataConfig` の `artistsError` などを指定すると、その操作は `DataAccessError` で失敗します。実際の通信エラーを起こさなくても、失敗時の振る舞いを検証できます。

```typescript
it('一部の取得に失敗してもガイドを作り、エラーを記録する', async () => {
  const layer = App.testDataAccessLayer({
    ...App.sampleDataConfig,
    artistsError: 'artists unavailable',
  })
  const guide = Option.getOrThrow(
    await runWith(App.travelGuide('Tower'), layer)
  )
  expect(guide.subjects).toEqual(['Midnight in Paris', 'Love Actually'])
  expect(guide.searchReport.errors).toEqual(['artists unavailable'])
})
```

#### 呼び出し回数を数える

サービスはただのオブジェクトなので、既存の実装をラップして観測用の実装を作れます。キャッシュのテストでは、下位の実装の呼び出し回数を数えています。

```typescript
/** DataAccess の呼び出し回数を数える */
const counting = (base: App.DataAccessShape) => {
  let calls = 0
  const track = <A, E>(effect: Effect.Effect<A, E>) =>
    Effect.suspend(() => {
      calls++
      return effect
    })
  const dataAccess: App.DataAccessShape = {
    findAttractions: (...args) => track(base.findAttractions(...args)),
    findArtistsFromLocation: (...args) =>
      track(base.findArtistsFromLocation(...args)),
    findMoviesAboutLocation: (...args) =>
      track(base.findMoviesAboutLocation(...args)),
    findHotelsNearLocation: (...args) =>
      track(base.findHotelsNearLocation(...args)),
  }
  return { dataAccess, calls: () => calls }
}

it('cachedDataAccessLayer は同じ問い合わせを再利用する', async () => {
  const { dataAccess, calls } = counting(
    App.createTestDataAccess(App.sampleDataConfig)
  )
  const layer = App.cachedDataAccessLayer.pipe(
    Layer.provide(Layer.succeed(App.DataAccess, dataAccess))
  )
  const guide = App.travelGuide('Tower')
  await runWith(Effect.all([guide, guide]), layer)
  // アトラクション、アーティスト、映画の 3 回だけ
  expect(calls()).toBe(3)
})
```

`Effect.suspend` を使っているので、数えているのは Effect を作った回数ではなく、実行した回数です。

```plantuml
@startuml
!theme plain

rectangle "テスト構成" {
  card "travelGuide\n(変更しない)" as app
  interface "DataAccess" as da

  rectangle "本番（本章では未実装）" as prod {
    class "外部 API を呼ぶ Layer" as live
  }

  rectangle "テスト" as test {
    class "testDataAccessLayer" as stub
    class "呼び出し回数を数える Layer" as counting
  }

  app --> da
  da <|.. live
  da <|.. stub
  da <|.. counting
}

note bottom of test
  テストデータを返す
  エラーケースも設定可能
end note

@enduml
```

### 12.3 TestClock - 仮想時間

タイムアウトや定期実行を実時間で待つと、テストは遅く不安定になります。`Effect.sleep` や `Schedule`、タイムアウトは、Effect の `Clock` サービスを通して時間を扱います。そのため、[TestClock](https://effect.website/docs/v4/testing/testclock/) に差し替えれば、時間をテスト側で進められます。

```typescript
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
```

手順が重要です。

1. `Effect.forkChild` でテスト対象を Fiber として起動します
2. `TestClock.adjust` で時計を進めます
3. `Fiber.join` で結果を受け取ります

テスト対象を直接 `yield*` すると、時計を進める処理に到達できず、`sleep` が終わりません。また、`adjust` で進めた時間が足りない場合も、`join` が完了しないので、テストはタイムアウトします。

[第 10 章](part-5.md)の関数は、次のようにテストしています。

```typescript
const after = <A>(ms: number, value: A) =>
  Effect.succeed(value).pipe(Effect.delay(ms))

it('timeout', async () => {
  await expect(
    runWithTestClock(C.timeout(after(1000, 42), 500), 1000)
  ).resolves.toEqual(Option.none())
  await expect(
    runWithTestClock(C.timeout(after(10, 42), 500), 500)
  ).resolves.toEqual(Option.some(42))
})

it('parSequence は順序を保ち、並列に実行する', async () => {
  const effect = C.parSequence([after(100, 1), after(50, 2)])
  // 逐次実行なら 150ms 必要になる
  await expect(runWithTestClock(effect, 100)).resolves.toEqual([1, 2])
})
```

1 秒の処理を含むテストも、実際には 1 秒待ちません。さらに「100 ミリ秒だけ進めて完了すること」を使うと、並列に実行されていることも検証できます。

```plantuml
@startuml
!theme plain

participant "テスト" as test
participant "テスト対象の Fiber" as fiber
participant "TestClock" as clock

test -> fiber : Effect.forkChild
fiber -> clock : sleep（待機する）
test -> clock : TestClock.adjust(ms)
clock -> fiber : 期限が来た sleep を再開
fiber --> test : Fiber.join で結果

@enduml
```

### 12.4 プロパティベーステスト

プロパティベーステストでは、ランダムな入力で不変条件を検証します。ジェネレータや検証の仕組みは自作せず、[fast-check](https://fast-check.dev/) を使います。fast-check は、失敗した場合に、より単純な反例を探す「縮小（shrinking）」や、再実行のためのシード表示も行います。

#### Arbitrary の定義

fast-check では、ランダムな値の作り方を `Arbitrary` で表現します。

```typescript
import fc from 'fast-check'

const location: fc.Arbitrary<App.Location> = fc
  .record({
    id: fc.nat().map((n) => `Q${n}`),
    name: fc.string(),
    population: fc.nat(10_000_000),
  })
  .map(({ id, name, population }) =>
    App.createLocation(id, name, population)
  )
const locations = fc.array(location)
const report: fc.Arbitrary<App.SearchReport> = fc.record({
  attractionsSearched: fc.nat(1000),
  artistsFound: fc.nat(1000),
  moviesFound: fc.nat(1000),
  errors: fc.array(fc.string()),
})
```

#### プロパティの検証

`fc.property` に Arbitrary と検証内容を渡し、`fc.assert` で実行します。デフォルトでは 100 回検証します。

```typescript
it('combineSearchReports は結合律を満たす', () => {
  fc.assert(
    fc.property(report, report, report, (a, b, c) => {
      const combine = App.combineSearchReports
      expect(combine(combine(a, b), c)).toEqual(combine(a, combine(b, c)))
    })
  )
})

it('フィルタ結果はすべて条件を満たし、元より増えない', () => {
  fc.assert(
    fc.property(locations, fc.nat(10_000_000), (all, min) => {
      const filtered = App.filterPopularLocations(all, min)
      expect(filtered.every((l) => l.population >= min)).toBe(true)
      expect(filtered.length).toBeLessThanOrEqual(all.length)
    })
  )
})
```

```plantuml
@startuml
!theme plain

rectangle "プロパティベーステスト" {
  card "fc.Arbitrary<A>" as arb
  card "ランダムデータ生成" as random
  card "プロパティ検証" as verify
  card "縮小して反例を報告" as shrink

  arb --> random
  random --> verify
  verify --> random : 成功なら繰り返し
  verify --> shrink : 失敗
}

@enduml
```

#### よく使う Arbitrary

| Arbitrary | 説明 |
|-----------|------|
| `fc.nat(max)` | 0 以上 `max` 以下の整数 |
| `fc.integer({ min, max })` | 範囲内の整数 |
| `fc.double(options)` | 浮動小数点数 |
| `fc.string()` | 文字列 |
| `fc.array(arb)` | 配列 |
| `fc.record({ ... })` | オブジェクト |
| `fc.option(arb)` | 値または `null` |
| `arb.map(f)` | 生成した値を変換 |

`fc.option` が生成するのは Effect の `Option` ではありません。`Option` が必要な場合は、`fc.option(arb).map(Option.fromNullOr)` のように変換します。

### 12.5 バリデーション

バリデーションの結果は [Result](https://effect.website/docs/v4/data-types/result/) で表現します。

```typescript
export const validateRating = (rating: number): Result.Result<number, string> =>
  rating >= 0 && rating <= 5
    ? Result.succeed(rating)
    : Result.fail('Rating must be between 0 and 5')
```

```typescript
import {
  validateAttractionName,
  validateLimit,
  validatePopulation,
  validateRating,
} from './ch11_application.js'

// 成功ケース
validateAttractionName('  Eiffel Tower ') // => Result.succeed('Eiffel Tower')
validateLimit(10) // => Result.succeed(10)
validatePopulation(1000000) // => Result.succeed(1000000)
validateRating(4.5) // => Result.succeed(4.5)

// 失敗ケース
Result.isFailure(validateAttractionName('')) // => true
Result.isFailure(validateLimit(0)) // => true
Result.isFailure(validatePopulation(-1)) // => true
Result.isFailure(validateRating(6)) // => true
```

境界値の判定は、プロパティベーステストでも確認できます。

```typescript
it('validateRating は 0 以上 5 以下だけを受け付ける', () => {
  fc.assert(
    fc.property(fc.double({ noNaN: true }), (rating) => {
      expect(Result.isSuccess(App.validateRating(rating))).toBe(
        rating >= 0 && rating <= 5
      )
    })
  )
})
```

### 12.6 Location フィルタリング

純粋関数で Location をフィルタリング、ソートします。

```typescript
import {
  filterPopularLocations,
  sortLocationsByPopulation,
  topPopularLocations,
  sampleLocation1,
  sampleLocation2,
  sampleLocation3,
} from './ch11_application.js'

const locations = [sampleLocation1, sampleLocation2, sampleLocation3]

// 人口でフィルタリング
filterPopularLocations(locations, 5000000).map((l) => l.name)
// => ['London', 'New York City']

// 人口の多い順にソート
sortLocationsByPopulation(locations).map((l) => l.name)
// => ['London', 'New York City', 'Paris']

// トップ N を取得
topPopularLocations(locations, 2).map((l) => l.name)
// => ['London', 'New York City']
```

### 12.7 テストピラミッド

```plantuml
@startuml
!theme plain

rectangle "テストピラミッド" {
  rectangle "E2E テスト\n(少数)" as e2e
  rectangle "統合テスト\n(中程度)" as integration
  rectangle "単体テスト + プロパティテスト\n(多数)" as unit
}

e2e -[hidden]down- integration
integration -[hidden]down- unit

note right of unit
  FP では純粋関数が多いため
  単体テストが非常に効果的
end note

@enduml
```

テスト用 Layer と TestClock を使うテストは、外部に接続せず高速に実行できます。一方、本番用の Layer が実際の外部サービスと正しく連携することは、スタブでは確認できないので、別途統合テストが必要です。

---

## まとめ

### Part VI で学んだこと

```plantuml
@startuml
!theme plain

rectangle "Part VI: 実践的なアプリケーション" {
  rectangle "第11章" as ch11 {
    card "Brand によるドメインモデル"
    card "Context.Service と Layer"
    card "Scope によるリソース管理"
    card "Ref ベースのキャッシュ"
    card "型付きエラーと SearchReport"
  }

  rectangle "第12章" as ch12 {
    card "テスト用 Layer"
    card "TestClock"
    card "プロパティベーステスト"
    card "バリデーション"
  }
}

ch11 --> ch12

@enduml
```

### 主要コンポーネント

| コンポーネント | 用途 |
|----------------|------|
| `Brand` | 型安全な識別子 |
| `Context.Service` | 依存するサービスの定義 |
| `Layer` | サービス実装の構築と合成 |
| `Data.TaggedError` | タグで区別できる型付きエラー |
| `Effect.acquireRelease` / `Scope` | リソースの安全な取得と解放 |
| `CacheRef<K, V>` | Ref を使ったキャッシュ |
| `SearchReport` | 検索統計とエラー追跡 |
| `TestClock` | 仮想時間によるテスト |
| fast-check | プロパティベーステスト |

### キーポイント

1. **サービスと Layer**: 依存は型の `R` に現れ、実装は実行の直前に提供する
2. **Layer の合成**: ロジックを変えずに、キャッシュなどの機能を追加する
3. **Scope でリソース管理**: 成功、失敗、中断のいずれでも解放する
4. **型付きエラー**: `E` に失敗の型が現れ、処理し終えると `never` になる
5. **SearchReport**: 部分的な失敗を記録し、テスト可能性と可観測性を高める
6. **テスト用の差し替え**: 依存は Layer で、時間は TestClock で制御する
7. **プロパティベーステスト**: ランダム入力で不変条件を検証する

### 学習の総括

```plantuml
@startuml
!theme plain
left to right direction

rectangle "FP の学習パス" {
  card "Part I\n基礎" as p1
  card "Part II\nイミュータブル操作" as p2
  card "Part III\n型による安全性" as p3
  card "Part IV\nEffect/Stream" as p4
  card "Part V\n並行処理" as p5
  card "Part VI\n実践" as p6
}

p1 --> p2
p2 --> p3
p3 --> p4
p4 --> p5
p5 --> p6

@enduml
```

---

## 演習問題

### 問題 1: サービスの追加

指定した場所の近くのレストランを検索する `RestaurantAccess` サービスを定義してください。また、レストラン名の一覧を返す関数と、テスト用の Layer も作成してください。

- 操作名は `findRestaurantsNearLocation`
- 失敗する場合は `DataAccessError`

<details>
<summary>解答</summary>

```typescript
import { Context, Effect, Layer } from 'effect'
import { DataAccessError, LocationId } from './ch11_application.js'

interface Restaurant {
  readonly name: string
  readonly cuisine: string
  readonly rating: number
}

class RestaurantAccess extends Context.Service<
  RestaurantAccess,
  {
    readonly findRestaurantsNearLocation: (
      locationId: LocationId,
      limit: number
    ) => Effect.Effect<readonly Restaurant[], DataAccessError>
  }
>()('exercise/RestaurantAccess') {}

const restaurantNames = (
  locationId: LocationId
): Effect.Effect<readonly string[], DataAccessError, RestaurantAccess> =>
  Effect.gen(function* () {
    const access = yield* RestaurantAccess
    const restaurants = yield* access.findRestaurantsNearLocation(locationId, 3)
    return restaurants.map((r) => r.name)
  })

// テスト用 Layer
const testRestaurantLayer = (
  restaurants: readonly Restaurant[]
): Layer.Layer<RestaurantAccess> =>
  Layer.succeed(RestaurantAccess, {
    findRestaurantsNearLocation: (_locationId, limit) =>
      Effect.succeed(restaurants.slice(0, limit)),
  })

// 使用例
await Effect.runPromise(
  restaurantNames(LocationId('Q90')).pipe(
    Effect.provide(
      testRestaurantLayer([{ name: 'Chez A', cuisine: 'French', rating: 4.5 }])
    )
  )
) // => ['Chez A']
```

既存の `DataAccessShape` にメソッドを追加することもできます。別のサービスにすると、レストランを使わないコードやスタブを変更せずに済みます。両方を使う場合は、`Layer.merge` で Layer をまとめます。

</details>

### 問題 2: プロパティベーステスト

以下の関数に対するプロパティベーステストを、fast-check で書いてください。

```typescript
const sortByRating = (hotels: readonly Hotel[]): readonly Hotel[] =>
  [...hotels].sort((a, b) => b.rating - a.rating)
```

<details>
<summary>解答</summary>

```typescript
import { it, expect } from 'vitest'
import fc from 'fast-check'
import { createHotel, sampleLocation1, type Hotel } from '../src/ch11_application.js'

const hotel: fc.Arbitrary<Hotel> = fc
  .record({
    name: fc.string(),
    rating: fc.double({ min: 0, max: 5, noNaN: true }),
  })
  .map(({ name, rating }) => createHotel(name, rating, sampleLocation1))

// プロパティ 1: 結果は降順にソートされている
it('降順にソートする', () => {
  fc.assert(
    fc.property(fc.array(hotel), (hotels) => {
      const sorted = sortByRating(hotels)
      sorted.slice(1).forEach((h, i) => {
        expect(sorted[i].rating).toBeGreaterThanOrEqual(h.rating)
      })
    })
  )
})

// プロパティ 2: 要素は過不足なく保たれる
it('要素を保つ', () => {
  fc.assert(
    fc.property(fc.array(hotel), (hotels) => {
      const sorted = sortByRating(hotels)
      expect(sorted).toHaveLength(hotels.length)
      expect(sorted).toEqual(expect.arrayContaining([...hotels]))
    })
  )
})
```

</details>

### 問題 3: リソースを持つ Layer

HTTP クライアントをサービスとして定義し、使い終わったら必ず `close` する Layer を実装してください。

<details>
<summary>解答</summary>

```typescript
import { Context, Effect, Layer } from 'effect'

class HttpClient extends Context.Service<
  HttpClient,
  { readonly get: (url: string) => Effect.Effect<string> }
>()('exercise/HttpClient') {}

const openClient = Effect.sync(() => ({
  get: (url: string) => Effect.succeed(`Response from ${url}`),
  close: () => console.log('Client closed'),
}))

const httpClientLayer: Layer.Layer<HttpClient> = Layer.effect(
  HttpClient,
  Effect.acquireRelease(openClient, (client) =>
    Effect.sync(() => client.close())
  )
)

// 使用例
const fetchData = (url: string) =>
  Effect.gen(function* () {
    const client = yield* HttpClient
    return yield* client.get(url)
  })

const result = await Effect.runPromise(
  fetchData('https://api.example.com/data').pipe(
    Effect.provide(httpClientLayer)
  )
) // 結果の取得後、client.close() が呼ばれる
```

`Layer.effect` の中で `acquireRelease` を使うと、リソースの寿命は Layer の寿命と同じになります。利用側は解放処理を意識する必要がありません。

</details>

### 問題 4: 複合バリデーション

複数のバリデーションを組み合わせて、Attraction を検証する関数を実装してください。失敗した場合は、すべてのエラーメッセージを返してください。

<details>
<summary>解答</summary>

```typescript
import { Option, Result } from 'effect'
import {
  createAttraction,
  createLocation,
  validateAttractionName,
  validatePopulation,
  type Attraction,
} from './ch11_application.js'

interface AttractionInput {
  readonly name: string
  readonly locationId: string
  readonly locationName: string
  readonly population: number
}

const errorsOf = <A>(result: Result.Result<A, string>): readonly string[] =>
  Result.match(result, {
    onSuccess: () => [],
    onFailure: (error) => [error],
  })

const validateAttractionInput = (
  input: AttractionInput
): Result.Result<Attraction, readonly string[]> => {
  const name = validateAttractionName(input.name)
  const population = validatePopulation(input.population)

  if (Result.isSuccess(name) && Result.isSuccess(population)) {
    const location = createLocation(
      input.locationId,
      input.locationName,
      population.success
    )
    return Result.succeed(
      createAttraction(name.success, Option.none(), location)
    )
  }

  return Result.fail([...errorsOf(name), ...errorsOf(population)])
}

// 使用例
validateAttractionInput({
  name: 'Eiffel Tower',
  locationId: 'Q90',
  locationName: 'Paris',
  population: 2161000,
}) // => 成功（Attraction）

validateAttractionInput({
  name: '',
  locationId: 'Q90',
  locationName: 'Paris',
  population: -1,
})
// => 失敗: ['Attraction name cannot be empty', 'Population cannot be negative']
```

`Result.flatMap` や `Result.all` で合成すると、最初の失敗で打ち切られます。すべてのエラーを集めたい場合は、このように各結果を独立に評価します。

</details>

---

## シリーズ全体の総括

本シリーズでは、「Grokking Functional Programming」の内容に沿って、関数型プログラミングの基礎から実践的なアプリケーション構築までを、TypeScript と Effect を使って学びました。

### 学んだ主な概念

| Part | 章 | 主な概念 |
|------|-----|----------|
| I | 1-2 | 純粋関数、参照透過性 |
| II | 3-5 | イミュータブルデータ、高階関数、flatMap |
| III | 6-7 | Option、Result、ADT |
| IV | 8-9 | Effect、Stream |
| V | 10 | 並行処理、Ref、Fiber、Scope、Semaphore |
| VI | 11-12 | サービスと Layer、リソース管理、テスト |

### 関数型プログラミングの利点

1. **予測可能性**: 純粋関数は同じ入力に対して常に同じ出力
2. **テスト容易性**: 純粋関数はそのまま、依存や時間は差し替えてテストできる
3. **合成可能性**: 小さな関数や Effect、Layer を組み合わせて複雑な処理を構築
4. **並行安全性**: イミュータブルデータとアトミックな Ref で競合状態を防ぐ
5. **型安全性**: 値の有無、失敗、依存を型で表現

### 次のステップ

- [Effect の公式ドキュメント](https://effect.website/docs/v4/getting-started/introduction/)で、Schema などの本シリーズで扱っていない機能を学ぶ
- 実際のプロジェクトで FP を適用する
- 型レベルプログラミングを学ぶ

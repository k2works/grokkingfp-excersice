# Part III: エラーハンドリングと Option/Result

本章では、関数型プログラミングにおける安全なエラーハンドリングを学びます。`null` や例外に頼らず、[Effect](https://effect.website/) の `Option` と `Result` を使って型安全にエラーを扱う方法を習得します。

---

## 第6章: Option 型による安全なエラーハンドリング

### 6.1 なぜ Option が必要か

従来のエラーハンドリングには問題があります。

```plantuml
@startuml
!theme plain

rectangle "従来のエラーハンドリング" {
  rectangle "null/undefined を返す" as null_ret {
    card "TypeError の危険"
    card "チェック漏れが起きやすい"
  }

  rectangle "例外をスローする" as exception {
    card "制御フローが複雑化"
    card "型に現れない"
  }
}

rectangle "Option による解決" as option {
  card "型で「値がないかもしれない」を表現"
  card "コンパイル時にチェック"
  card "純粋関数のまま"
}

null_ret --> option : 置き換え
exception --> option : 置き換え

@enduml
```

### 6.2 Option の基本

Effect の [`Option<A>`](https://effect.website/docs/v4/data-types/option) は「`A` 型の値があるか、ないか」を表す型です。

```plantuml
@startuml
!theme plain

rectangle "Option<A>" as option {
  rectangle "Some<A>" as some {
    card "値が存在する"
    card "value: A を保持"
  }

  rectangle "None" as none {
    card "値が存在しない"
    card "null/undefined の代わり"
  }
}

@enduml
```

`Option.some(value)` で値がある状態を、`Option.none()` で値がない状態を作ります。`none` は関数呼び出しである点に注意してください。

**ソースファイル**: `app/typescript/src/ch06_error_handling.ts`

```typescript
import { Array as Arr, Option, Order, pipe } from 'effect'

// 安全な除算
const safeDivide = (a: number, b: number): Option.Option<number> =>
  b === 0 ? Option.none() : Option.some(Math.floor(a / b))

safeDivide(10, 2)  // some(5)
safeDivide(10, 0)  // none

// 文字列を数値に安全に変換する
const parseNumber = (s: string): Option.Option<number> => {
  const n = parseInt(s, 10)
  return isNaN(n) ? Option.none() : Option.some(n)
}

parseNumber("42")   // some(42)
parseNumber("abc")  // none
```

配列の要素取得は、`Array` モジュール（本シリーズでは組み込みの `Array` と区別するため `Arr` という名前でインポートします）が `Option` を返してくれます。

```typescript
const safeHead = <T>(arr: readonly T[]): Option.Option<T> =>
  Arr.head(arr)

const safeLast = <T>(arr: readonly T[]): Option.Option<T> =>
  Arr.last(arr)

const safeGet = <T>(arr: readonly T[], index: number): Option.Option<T> =>
  Arr.get(arr, index)

safeHead([1, 2, 3])     // some(1)
safeLast([1, 2, 3])     // some(3)
safeGet([1, 2, 3], 10)  // none
```

### 6.3 TV番組のパース例

TV番組の文字列をパースする例で Option の使い方を学びます。

```typescript
interface TvShow {
  readonly title: string
  readonly start: number
  readonly end: number
}

const createTvShow = (
  title: string,
  start: number,
  end: number
): TvShow => ({ title, start, end })

// 入力例: "Breaking Bad (2008-2013)"
// 期待する出力: { title: "Breaking Bad", start: 2008, end: 2013 }
```

#### Option を使わない方法（問題あり）

```typescript
// 問題のあるコード - 無効な入力を型で表現できない
const parseShowUnsafe = (rawShow: string): TvShow => {
  const bracketOpen = rawShow.indexOf('(')
  const bracketClose = rawShow.indexOf(')')
  const dash = rawShow.indexOf('-')

  const name = rawShow.substring(0, bracketOpen).trim()
  const yearStart = parseInt(rawShow.substring(bracketOpen + 1, dash))
  const yearEnd = parseInt(rawShow.substring(dash + 1, bracketClose))

  return { title: name, start: yearStart, end: yearEnd }
}

// 無効な入力で NaN やおかしな結果になる
```

#### Option を使う方法

`Option.gen` を使うと、複数の `Option` を上から順に書き下せます。`yield*` で `Some` の中身を取り出し、どれか一つでも `None` なら、その時点で全体が `None` になります（[ジェネレータの使い方](https://effect.website/docs/v4/getting-started/using-generators)）。

```typescript
const parseShow = (rawShow: string): Option.Option<TvShow> =>
  Option.gen(function* () {
    const title = yield* extractName(rawShow)
    const start = yield* pipe(
      extractYearStart(rawShow),
      Option.orElse(() => extractSingleYear(rawShow))
    )
    const end = yield* pipe(
      extractYearEnd(rawShow),
      Option.orElse(() => extractSingleYear(rawShow))
    )
    return createTvShow(title, start, end)
  })

// 正常ケース
parseShow("Breaking Bad (2008-2013)")
// some({ title: "Breaking Bad", start: 2008, end: 2013 })

// 異常ケース → none が返される（例外なし）
parseShow("The Wire 2002-2008")  // none
```

### 6.4 小さな関数から組み立てる

複雑なパース処理を小さな関数に分解します。

```typescript
// 名前を抽出
const extractName = (rawShow: string): Option.Option<string> => {
  const bracketOpen = rawShow.indexOf('(')
  if (bracketOpen > 0) {
    return Option.some(rawShow.substring(0, bracketOpen).trim())
  }
  return Option.none()
}

// 開始年を抽出
const extractYearStart = (rawShow: string): Option.Option<number> => {
  const bracketOpen = rawShow.indexOf('(')
  const dash = rawShow.indexOf('-')
  if (bracketOpen !== -1 && dash > bracketOpen + 1) {
    const yearStr = rawShow.substring(bracketOpen + 1, dash)
    return parseNumber(yearStr)
  }
  return Option.none()
}

// 終了年を抽出
const extractYearEnd = (rawShow: string): Option.Option<number> => {
  const dash = rawShow.indexOf('-')
  const bracketClose = rawShow.indexOf(')')
  if (dash !== -1 && bracketClose > dash + 1) {
    const yearStr = rawShow.substring(dash + 1, bracketClose)
    return parseNumber(yearStr)
  }
  return Option.none()
}

// 単年を抽出（"Chernobyl (2019)" のような形式用）
const extractSingleYear = (rawShow: string): Option.Option<number> => {
  const dash = rawShow.indexOf('-')
  const bracketOpen = rawShow.indexOf('(')
  const bracketClose = rawShow.indexOf(')')
  if (dash === -1 && bracketOpen !== -1 && bracketClose > bracketOpen + 1) {
    const yearStr = rawShow.substring(bracketOpen + 1, bracketClose)
    return parseNumber(yearStr)
  }
  return Option.none()
}
```

```plantuml
@startuml
!theme plain

rectangle "パース処理の分解" {
  card "\"Breaking Bad (2008-2013)\"" as input

  rectangle "小さな関数" as funcs {
    card "extractName" as name
    card "extractYearStart" as start
    card "extractYearEnd" as end_year
    card "extractSingleYear" as single
  }

  card "Option<TvShow>" as output

  input --> funcs
  funcs --> output : Option.gen で合成
}

@enduml
```

### 6.5 orElse によるフォールバック

`Option.orElse` を使って、最初の Option が `None` の場合に代替を試すことができます。

```typescript
const seven: Option.Option<number> = Option.some(7)
const eight: Option.Option<number> = Option.some(8)
const nothing: Option.Option<number> = Option.none()

pipe(seven, Option.orElse(() => eight))    // some(7) - 最初が some なのでそのまま
pipe(nothing, Option.orElse(() => eight))  // some(8) - 最初が none なので代替を使用
```

#### 単年の番組に対応する

```typescript
// これで単年の番組もパースできる
parseShow("Chernobyl (2019)")
// some({ title: "Chernobyl", start: 2019, end: 2019 })
```

### 6.6 Option の主要な操作

| 操作 | 説明 | 例 |
|------|------|-----|
| `Option.map` | 値があれば変換 | `pipe(Option.some(5), Option.map(x => x * 2))` → `some(10)` |
| `Option.flatMap` | 値があれば Option を返す関数を適用 | `pipe(Option.some(5), Option.flatMap(x => Option.some(x * 2)))` → `some(10)` |
| `Option.filter` | 条件を満たさなければ none | `pipe(Option.some(5), Option.filter(x => x > 10))` → `none` |
| `Option.orElse` | none なら代替の Option を使用 | `pipe(Option.none(), Option.orElse(() => Option.some(5)))` → `some(5)` |
| `Option.getOrElse` | none ならデフォルト値 | `pipe(Option.none(), Option.getOrElse(() => 0))` → `0` |
| `Option.match` | some と none の両方を処理して値にする | `pipe(Option.some(5), Option.match({ onNone: () => 0, onSome: x => x }))` → `5` |

```typescript
const year: Option.Option<number> = Option.some(996)
const noYear: Option.Option<number> = Option.none()

// map
pipe(year, Option.map(y => y * 2))    // some(1992)
pipe(noYear, Option.map(y => y * 2))  // none

// flatMap
pipe(year, Option.flatMap(y => Option.some(y * 2)))  // some(1992)

// filter
pipe(year, Option.filter(y => y < 2020))  // some(996)
pipe(year, Option.filter(y => y > 2020))  // none

// getOrElse
pipe(year, Option.getOrElse(() => 2020))    // 996
pipe(noYear, Option.getOrElse(() => 2020))  // 2020
```

#### forall と exists

`Option.match` を使うと、`Option` の中身に対する述語判定を自分で定義できます。`None` の扱いが `forall` と `exists` で異なります。

```typescript
// None の場合は true
const forallOption = <A>(
  opt: Option.Option<A>,
  predicate: (a: A) => boolean
): boolean =>
  pipe(
    opt,
    Option.match({
      onNone: () => true,
      onSome: (a) => predicate(a),
    })
  )

// None の場合は false
const existsOption = <A>(
  opt: Option.Option<A>,
  predicate: (a: A) => boolean
): boolean =>
  pipe(
    opt,
    Option.match({
      onNone: () => false,
      onSome: (a) => predicate(a),
    })
  )

forallOption(Option.some(5), x => x < 10)   // true
forallOption(Option.none(), x => x < 10)    // true
existsOption(Option.some(15), x => x < 10)  // false
existsOption(Option.none(), x => x < 10)    // false
```

#### Option への変換と検索

```typescript
// null/undefined を Option に変換する
const fromNullable = <A>(a: A | null | undefined): Option.Option<A> =>
  Option.fromNullishOr(a)

// 条件を満たす場合のみ Some を返す
const fromPredicate = <A>(
  a: A,
  predicate: (a: A) => boolean
): Option.Option<A> => pipe(a, Option.liftPredicate(predicate))

// 条件に合う最初の要素を検索する
const findFirst = <A>(
  arr: readonly A[],
  predicate: (a: A) => boolean
): Option.Option<A> => Arr.findFirst(arr, (a) => predicate(a))

// 配列内の最大値を安全に取得する
const safeMax = (numbers: readonly number[]): Option.Option<number> =>
  Arr.isReadonlyArrayNonEmpty(numbers)
    ? Option.some(Arr.max(numbers, Order.Number))
    : Option.none()

fromNullable(null)        // none
fromPredicate(5, x => x > 0)  // some(5)
findFirst([1, 2, 3, 4, 5], x => x > 3)  // some(4)
safeMax([1, 5, 3])        // some(5)
safeMax([])               // none
```

`Arr.max` は空でない配列だけを受け付けます。そのため、`Arr.isReadonlyArrayNonEmpty` で確認してから呼び出します。

### 6.7 エラーハンドリング戦略

複数の要素をパースする場合、2つの戦略があります。

```plantuml
@startuml
!theme plain

rectangle "エラーハンドリング戦略" {
  rectangle "Best-effort 戦略" as best {
    card "パースできたものだけ返す"
    card "エラーは無視"
    card "readonly TvShow[] を返す"
  }

  rectangle "All-or-nothing 戦略" as all {
    card "全部成功するか、全部失敗"
    card "一つでも失敗したら none"
    card "Option<readonly TvShow[]> を返す"
  }
}

@enduml
```

#### Best-effort 戦略

```typescript
const parseShowsBestEffort = (
  rawShows: readonly string[]
): readonly TvShow[] =>
  pipe(
    rawShows,
    Arr.map((rawShow) => parseShow(rawShow)),
    Arr.getSomes // None を除去して Some の値だけを抽出
  )

const rawShows = [
  "Breaking Bad (2008-2013)",
  "The Wire 2002 2008",        // 無効な形式
  "Mad Men (2007-2015)"
]

parseShowsBestEffort(rawShows)
// [{ title: "Breaking Bad", ... }, { title: "Mad Men", ... }]
// 無効なものは無視される
```

#### All-or-nothing 戦略

`Option.all` は `Option` の配列を「配列の `Option`」にまとめます。

```typescript
const parseShowsAllOrNothing = (
  rawShows: readonly string[]
): Option.Option<readonly TvShow[]> =>
  Option.all(rawShows.map((rawShow) => parseShow(rawShow)))

// 全部成功 → some([...])
parseShowsAllOrNothing(["Breaking Bad (2008-2013)", "Mad Men (2007-2015)"])
// some([{ title: "Breaking Bad", ... }, { title: "Mad Men", ... }])

// 一つでも失敗 → none
parseShowsAllOrNothing(["Breaking Bad (2008-2013)", "Invalid"])
// none
```

---

## 第7章: Result 型と複合的なエラー処理

### 7.1 Option の限界

`Option` は「値があるかないか」しか表現できません。**なぜ失敗したのか**を伝えられません。

```plantuml
@startuml
!theme plain

rectangle "Option vs Result" {
  rectangle "Option<A>" as opt {
    card "Some" as some
    card "None" as none
    none -[hidden]-> some
  }

  rectangle "Result<A, E>" as result {
    card "Success" as success
    card "Failure" as failure
    failure -[hidden]-> success
  }

  opt --> result : 進化
}

note bottom of none
  失敗理由が分からない
end note

note bottom of failure
  エラー情報を保持できる
end note

@enduml
```

### 7.2 Result の基本

**ソースファイル**: `app/typescript/src/ch07_result.ts`

[`Result<A, E>`](https://effect.website/docs/v4/data-types/result) は「`A` 型の成功値か、`E` 型のエラーか」を表す型です。他のライブラリや言語で `Either` と呼ばれる型にあたります。

| 状態 | 作り方 | 値の取り出し先 |
|------|--------|----------------|
| `Success` | `Result.succeed(value)` | `.success` |
| `Failure` | `Result.fail(error)` | `.failure` |

> **型引数の順序に注意**: `Result<A, E>` は「**成功**、エラー」の順です。`Either<E, A>`（エラー、成功の順）に慣れている場合は、順序が逆になることに気を付けてください。`Option<A>` と同じく、成功値の型が先頭に来ます。エラー型 `E` を省略すると `never` になります。

```typescript
import { Array as Arr, Data, Option, Result, pipe } from 'effect'

const safeDivideR = (a: number, b: number): Result.Result<number, string> =>
  b === 0 ? Result.fail('Division by zero') : Result.succeed(Math.floor(a / b))

safeDivideR(10, 2)  // succeed(5)
safeDivideR(10, 0)  // fail("Division by zero")

const parseNumberR = (s: string): Result.Result<number, string> => {
  const n = parseInt(s, 10)
  return isNaN(n) ? Result.fail(`Cannot parse '${s}' as number`) : Result.succeed(n)
}

parseNumberR("42")   // succeed(42)
parseNumberR("abc")  // fail("Cannot parse 'abc' as number")
```

中身を調べるには、`Result.isSuccess` / `Result.isFailure` で型を絞り込むか、`Result.match` で両方のケースを処理します。

```typescript
const result = safeDivideR(10, 2)

if (Result.isSuccess(result)) {
  console.log(result.success)
} else {
  console.log(result.failure)
}

const message = Result.match(result, {
  onSuccess: (value) => `Result: ${value}`,
  onFailure: (error) => `Error: ${error}`,
})
// "Result: 5"
```

### 7.3 Result を使ったパース

```typescript
const extractNameR = (rawShow: string): Result.Result<string, string> => {
  const bracketOpen = rawShow.indexOf('(')
  if (bracketOpen > 0) {
    return Result.succeed(rawShow.substring(0, bracketOpen).trim())
  }
  return Result.fail(`Can't extract name from ${rawShow}`)
}

extractNameR("The Wire (2002-2008)")  // succeed("The Wire")
extractNameR("(2022)")                // fail("Can't extract name from (2022)")
```

`Result.mapError` はエラー側だけを変換します。下位の関数のエラーを、呼び出し元の文脈に合ったメッセージに置き換えられます。

```typescript
const extractYearStartR = (rawShow: string): Result.Result<number, string> => {
  const bracketOpen = rawShow.indexOf('(')
  const dash = rawShow.indexOf('-')
  if (bracketOpen !== -1 && dash > bracketOpen + 1) {
    const yearStr = rawShow.substring(bracketOpen + 1, dash)
    return pipe(
      parseNumberR(yearStr),
      Result.mapError(() => `Can't parse start year from ${rawShow}`)
    )
  }
  return Result.fail(`Can't extract start year from ${rawShow}`)
}

extractYearStartR("(-)")  // fail("Can't extract start year from (-)")
```

終了年と単年の抽出も同じ形で定義します。

```typescript
const extractYearEndR = (rawShow: string): Result.Result<number, string> => {
  const dash = rawShow.indexOf('-')
  const bracketClose = rawShow.indexOf(')')
  if (dash !== -1 && bracketClose > dash + 1) {
    const yearStr = rawShow.substring(dash + 1, bracketClose)
    return pipe(
      parseNumberR(yearStr),
      Result.mapError(() => `Can't parse end year from ${rawShow}`)
    )
  }
  return Result.fail(`Can't extract end year from ${rawShow}`)
}

const extractSingleYearR = (
  rawShow: string
): Result.Result<number, string> => {
  const dash = rawShow.indexOf('-')
  const bracketOpen = rawShow.indexOf('(')
  const bracketClose = rawShow.indexOf(')')
  if (dash === -1 && bracketOpen !== -1 && bracketClose > bracketOpen + 1) {
    const yearStr = rawShow.substring(bracketOpen + 1, bracketClose)
    return pipe(
      parseNumberR(yearStr),
      Result.mapError(() => `Can't parse single year from ${rawShow}`)
    )
  }
  return Result.fail(`Can't extract single year from ${rawShow}`)
}
```

これらを `Result.gen` と `Result.orElse` で組み立てます。構造は `Option` 版の `parseShow` とそっくりです。

```typescript
const parseShowR = (rawShow: string): Result.Result<TvShow, string> =>
  Result.gen(function* () {
    const title = yield* extractNameR(rawShow)
    const start = yield* pipe(
      extractYearStartR(rawShow),
      Result.orElse(() => extractSingleYearR(rawShow))
    )
    const end = yield* pipe(
      extractYearEndR(rawShow),
      Result.orElse(() => extractSingleYearR(rawShow))
    )
    return createTvShow(title, start, end)
  })

parseShowR("Breaking Bad (2008-2013)")
// succeed({ title: "Breaking Bad", start: 2008, end: 2013 })

parseShowR("()")
// fail("Can't extract name from ()")
```

`Result.gen` は最初の `Failure` で処理を打ち切り、そのエラーを返します。`orElse` で両方とも失敗した場合に残るのは、後から試した代替側のエラーです。

### 7.4 Result の主要な操作

| 操作 | 説明 |
|------|------|
| `Result.map` | 成功値を変換する |
| `Result.mapError` | エラー値を変換する |
| `Result.flatMap` | 成功値に Result を返す関数を適用する |
| `Result.orElse` | 失敗なら代替の Result を使う |
| `Result.getOrElse` | 失敗ならエラー値から代わりの値を作る |
| `Result.match` | 成功と失敗の両方を処理して値にする |
| `Result.all` | 複数の Result をまとめる |

```typescript
pipe(safeDivideR(10, 2), Result.map(x => x * 2))                  // succeed(10)
pipe(safeDivideR(10, 2), Result.flatMap(x => safeDivideR(x, 0)))  // fail("Division by zero")
pipe(safeDivideR(10, 0), Result.getOrElse(() => 0))               // 0
```

### 7.5 Option と Result の相互変換

`Result.fromOption` で `Option` を `Result` に変換できます。`None` のときに使うエラー値を指定します。逆に、`Result.getSuccess` はエラー情報を捨てて `Option` にします。

```typescript
const optionToResult = <A, E>(
  opt: Option.Option<A>,
  errorValue: E
): Result.Result<A, E> => pipe(opt, Result.fromOption(() => errorValue))

const resultToOption = <A, E>(result: Result.Result<A, E>): Option.Option<A> =>
  Result.getSuccess(result)

optionToResult(Option.some(5), "no value")  // succeed(5)
optionToResult(Option.none(), "no value")   // fail("no value")

resultToOption(Result.succeed(5))     // some(5)
resultToOption(Result.fail("error"))  // none
```

### 7.6 代数的データ型（ADT）

TypeScript では **discriminated union**（タグ付きユニオン）を使って直和型を表現します。Effect の [`Data.taggedEnum`](https://effect.website/docs/v4/data-types/data) を使うと、型定義から次のものがまとめて手に入ります。

- バリアントごとのコンストラクタ（例: `YearsActive.StillActive`）
- 型ガード `$is`
- 網羅的なパターンマッチ `$match`

#### 直和型（Sum Type）

複数の選択肢を **OR** で表す型です。

```typescript
// 音楽ジャンルを表す直和型
type MusicGenre = 'HeavyMetal' | 'Pop' | 'HardRock' | 'Grunge'

// 活動期間を表す直和型
type YearsActive = Data.TaggedEnum<{
  StillActive: { readonly since: number }
  ActiveBetween: { readonly start: number; readonly end: number }
}>

const YearsActive = Data.taggedEnum<YearsActive>()

// コンストラクタ関数
const stillActive = (since: number): YearsActive =>
  YearsActive.StillActive({ since })

const activeBetween = (start: number, end: number): YearsActive =>
  YearsActive.ActiveBetween({ start, end })
```

`YearsActive` 型の値は `_tag` プロパティを持つオブジェクトです。たとえば `stillActive(1981)` の `_tag` は `'StillActive'` になります。

#### 直積型（Product Type）

複数のフィールドを **AND** で組み合わせる型です。

```typescript
type Location = 'US' | 'England' | 'Australia'

interface Artist {
  readonly name: string
  readonly genre: MusicGenre
  readonly origin: Location
  readonly yearsActive: YearsActive
}

const createArtist = (
  name: string,
  genre: MusicGenre,
  origin: Location,
  yearsActive: YearsActive
): Artist => ({ name, genre, origin, yearsActive })

const sampleArtists: readonly Artist[] = [
  createArtist('Metallica', 'HeavyMetal', 'US', stillActive(1981)),
  createArtist('Led Zeppelin', 'HardRock', 'England', activeBetween(1968, 1980)),
  createArtist('Bee Gees', 'Pop', 'Australia', activeBetween(1958, 2003)),
]
```

```plantuml
@startuml
!theme plain

rectangle "代数的データ型（ADT）" {
  rectangle "直積型（Product Type）" as product {
    card "interface / type"
    card "A AND B AND C"
    card "フィールドの組み合わせ"
  }

  rectangle "直和型（Sum Type）" as sum {
    card "Data.TaggedEnum"
    card "A OR B OR C"
    card "選択肢のいずれか"
  }
}

note bottom of product
  Artist = name AND genre AND origin AND yearsActive
end note

note bottom of sum
  YearsActive = StillActive OR ActiveBetween
end note

@enduml
```

### 7.7 パターンマッチング

`$match` には、バリアントごとの処理を渡します（[パターンマッチング](https://effect.website/docs/v4/code-style/pattern-matching)）。

```typescript
const wasArtistActive = (
  artist: Artist,
  yearStart: number,
  yearEnd: number
): boolean =>
  YearsActive.$match(artist.yearsActive, {
    StillActive: ({ since }) => since <= yearEnd,
    ActiveBetween: ({ start, end }) => start <= yearEnd && end >= yearStart,
  })

const activeLength = (artist: Artist, currentYear: number): number =>
  YearsActive.$match(artist.yearsActive, {
    StillActive: ({ since }) => currentYear - since,
    ActiveBetween: ({ start, end }) => end - start,
  })

const metallica = createArtist('Metallica', 'HeavyMetal', 'US', stillActive(1981))
const ledZeppelin = createArtist('Led Zeppelin', 'HardRock', 'England', activeBetween(1968, 1980))

activeLength(metallica, 2024)    // 43
activeLength(ledZeppelin, 2024)  // 12
```

```plantuml
@startuml
!theme plain

rectangle "パターンマッチング" {
  card "artist.yearsActive" as input

  rectangle "YearsActive.$match" as match_block {
    card "StillActive: ({ since }) =>" as case1
    card "ActiveBetween: ({ start, end }) =>" as case2
  }

  card "結果" as result

  input --> match_block
  match_block --> result
}

note bottom
  ケースが不足していると
  コンパイルエラーになる
end note

@enduml
```

`_tag` を `switch` 文で分岐する書き方も引き続き使えます。`$match` は、網羅していないケースがあれば型エラーになり、各ハンドラの引数も自動的に絞り込まれます。

### 7.8 検索条件のモデリング

検索条件も ADT でモデリングできます。

```typescript
type SearchCondition = Data.TaggedEnum<{
  SearchByGenre: { readonly genres: readonly MusicGenre[] }
  SearchByOrigin: { readonly locations: readonly Location[] }
  SearchByActiveYears: { readonly start: number; readonly end: number }
}>

const SearchCondition = Data.taggedEnum<SearchCondition>()

const searchByGenre = (
  genres: readonly MusicGenre[]
): SearchCondition => SearchCondition.SearchByGenre({ genres })

const searchByOrigin = (
  locations: readonly Location[]
): SearchCondition => SearchCondition.SearchByOrigin({ locations })

const searchByActiveYears = (
  start: number,
  end: number
): SearchCondition => SearchCondition.SearchByActiveYears({ start, end })

const matchesCondition = (
  artist: Artist,
  condition: SearchCondition
): boolean =>
  SearchCondition.$match(condition, {
    SearchByGenre: ({ genres }) => genres.includes(artist.genre),
    SearchByOrigin: ({ locations }) => locations.includes(artist.origin),
    SearchByActiveYears: ({ start, end }) =>
      wasArtistActive(artist, start, end),
  })

// 全ての条件を満たすアーティストを検索する
const searchArtists = (
  artists: readonly Artist[],
  conditions: readonly SearchCondition[]
): readonly Artist[] =>
  pipe(
    artists,
    Arr.filter((artist) =>
      conditions.every((condition) => matchesCondition(artist, condition))
    )
  )

// 使用例
searchArtists(sampleArtists, [
  searchByGenre(['HeavyMetal']),
  searchByOrigin(['US'])
])
// [Metallica]
```

いずれかの条件を満たせばよい場合の `searchArtistsAny` は、`every` を `some` に置き換えたものです。

### 7.9 Result を使ったバリデーション

```typescript
const validateAge = (age: number): Result.Result<number, string> => {
  if (age < 0) return Result.fail('Age cannot be negative')
  if (age > 150) return Result.fail('Age cannot be greater than 150')
  return Result.succeed(age)
}

const validateUsername = (username: string): Result.Result<string, string> => {
  if (username.length === 0) return Result.fail('Username cannot be empty')
  if (username.length < 3)
    return Result.fail('Username must be at least 3 characters')
  return Result.succeed(username)
}

const validateEmail = (email: string): Result.Result<string, string> => {
  const emailRegex = /^[^\s@]+@[^\s@]+\.[^\s@]+$/
  if (!emailRegex.test(email)) return Result.fail('Invalid email format')
  return Result.succeed(email)
}

interface User {
  readonly username: string
  readonly email: string
  readonly age: number
}

// 複数のバリデーションを組み合わせる
const validateUser = (
  username: string,
  email: string,
  age: number
): Result.Result<User, string> =>
  Result.all({
    username: validateUsername(username),
    email: validateEmail(email),
    age: validateAge(age),
  })

validateUser('alice', 'alice@example.com', 25)
// succeed({ username: 'alice', email: 'alice@example.com', age: 25 })

validateUser('', 'alice@example.com', 25)
// fail('Username cannot be empty')
```

`Result.all` にオブジェクトを渡すと、全て成功した場合は同じキーを持つオブジェクトが成功値になります。失敗がある場合は、**最初の** `Failure` だけが返ります。エラーを全て集めるわけではありません。

#### 配列と組み合わせる

第6章の2つの戦略は、`Result` でも同じように書けます。

```typescript
// All-or-nothing: 全て成功した場合のみ結果を返す
const traverseArrayR = <A, B, E>(
  arr: readonly A[],
  f: (a: A) => Result.Result<B, E>
): Result.Result<readonly B[], E> => Result.all(arr.map((a) => f(a)))

// Best-effort: 成功した要素のみを収集する
const collectSuccesses = <A, B, E>(
  arr: readonly A[],
  f: (a: A) => Result.Result<B, E>
): readonly B[] =>
  pipe(
    arr,
    Arr.map((a) => Result.getSuccess(f(a))),
    Arr.getSomes
  )

traverseArrayR(["1", "2", "3"], parseNumberR)    // succeed([1, 2, 3])
traverseArrayR(["1", "abc", "3"], parseNumberR)  // fail("Cannot parse 'abc' as number")
collectSuccesses(["1", "abc", "3"], parseNumberR)  // [1, 3]
```

### 7.10 支払い方法の例（ADT）

`$match` に値を渡さずハンドラだけを渡すと、「値を受け取る関数」が返ります。

```typescript
type PaymentMethod = Data.TaggedEnum<{
  CreditCard: { readonly number: string; readonly expiry: string }
  BankTransfer: { readonly accountNumber: string }
  Cash: {}
}>

const PaymentMethod = Data.taggedEnum<PaymentMethod>()

const creditCard = (number: string, expiry: string): PaymentMethod =>
  PaymentMethod.CreditCard({ number, expiry })

const bankTransfer = (accountNumber: string): PaymentMethod =>
  PaymentMethod.BankTransfer({ accountNumber })

const cash = (): PaymentMethod => PaymentMethod.Cash()

const describePayment: (method: PaymentMethod) => string =
  PaymentMethod.$match({
    CreditCard: ({ number }) => `Credit card ending in ${number}`,
    BankTransfer: ({ accountNumber }) =>
      `Bank transfer to account ${accountNumber}`,
    Cash: () => 'Cash payment',
  })

describePayment(creditCard('1234', '12/25'))
// "Credit card ending in 1234"
```

---

## まとめ

### Part III で学んだこと

```plantuml
@startuml
!theme plain

rectangle "Part III: エラーハンドリング" {
  rectangle "第6章" as ch6 {
    card "Option<A>"
    card "Some / None"
    card "orElse"
    card "Option.gen による合成"
    card "エラーハンドリング戦略"
  }

  rectangle "第7章" as ch7 {
    card "Result<A, E>"
    card "Success / Failure"
    card "エラーメッセージの保持"
    card "ADT（代数的データ型）"
    card "Data.taggedEnum と $match"
  }
}

ch6 --> ch7

@enduml
```

### Option vs Result の使い分け

| 状況 | 使用する型 |
|------|------------|
| 値があるかないかだけが重要 | `Option<A>` |
| 失敗理由を伝える必要がある | `Result<A, E>` |
| 検索結果が見つからない | `Option<A>` |
| バリデーションエラーを伝える | `Result<A, string>` |
| 複数のエラー種別がある | `Result<A, ErrorType>` |

### Scala vs TypeScript（Effect）比較

| Scala | TypeScript (Effect) | 説明 |
|-------|---------------------|------|
| `Some(value)` | `Option.some(value)` | Option の Some |
| `None` | `Option.none()` | Option の None |
| `Right(value)` | `Result.succeed(value)` | 成功値 |
| `Left(error)` | `Result.fail(error)` | エラー値 |
| `Either[E, A]` | `Result.Result<A, E>` | 型引数の順序が逆 |
| `option.map(f)` | `pipe(option, Option.map(f))` | Option の map |
| `either.flatMap(f)` | `pipe(result, Result.flatMap(f))` | flatMap |
| `for { ... } yield` | `Option.gen` / `Result.gen` | 合成 |
| `option.toRight(error)` | `Result.fromOption(() => error)(option)` | Option → Result |
| `enum` | `Data.TaggedEnum` | 直和型 |
| `case class` | `interface` | 直積型 |
| `match { case ... }` | `$match` | パターンマッチング |

### キーポイント

1. **Option**: 値の有無を型で表現する
2. **Result**: 成功/失敗とエラー情報を型で表現する（型引数は成功、エラーの順）
3. **Option.gen / Result.gen**: 複数の Option/Result を上から順に組み合わせる
4. **orElse**: フォールバックを提供する
5. **ADT**: 直積型と直和型でドメインを正確にモデリングする
6. **Data.taggedEnum**: コンストラクタ、型ガード、パターンマッチをまとめて生成する
7. **$match**: 全ケースの網羅をコンパイラが確認する

### 次のステップ

Part IV では、以下のトピックを学びます:

- Effect 型による副作用の記述
- 非同期処理と型付きエラー
- Stream による無限シーケンスの処理

---

## 演習問題

### 問題 1: Option の基本

以下の関数を実装してください。

```typescript
const safeDivide = (a: number, b: number): Option.Option<number> => ???

// 期待される動作
// safeDivide(10, 2) → some(5)
// safeDivide(10, 0) → none
// safeDivide(7, 2)  → some(3)
```

<details>
<summary>解答</summary>

```typescript
import { Option } from 'effect'

const safeDivide = (a: number, b: number): Option.Option<number> =>
  b === 0 ? Option.none() : Option.some(Math.floor(a / b))
```

</details>

### 問題 2: Option の合成

以下の関数を実装してください。2つの数値文字列を受け取り、その合計を返します。

```typescript
const addStrings = (a: string, b: string): Option.Option<number> => ???

// 期待される動作
// addStrings("10", "20")  → some(30)
// addStrings("10", "abc") → none
// addStrings("xyz", "20") → none
```

<details>
<summary>解答</summary>

```typescript
const addStrings = (a: string, b: string): Option.Option<number> =>
  Option.gen(function* () {
    const x = yield* parseNumber(a)
    const y = yield* parseNumber(b)
    return x + y
  })
```

</details>

### 問題 3: Result によるバリデーション

以下の関数を実装してください。年齢を検証し、失敗した場合はエラーメッセージを返します。

```typescript
const validateAge = (age: number): Result.Result<number, string> => ???

// 期待される動作
// validateAge(25)  → succeed(25)
// validateAge(-5)  → fail("Age cannot be negative")
// validateAge(200) → fail("Age cannot be greater than 150")
```

<details>
<summary>解答</summary>

```typescript
import { Result } from 'effect'

const validateAge = (age: number): Result.Result<number, string> => {
  if (age < 0) return Result.fail('Age cannot be negative')
  if (age > 150) return Result.fail('Age cannot be greater than 150')
  return Result.succeed(age)
}
```

</details>

### 問題 4: パターンマッチング

以下の直和型とパターンマッチングを使った関数を実装してください。

```typescript
type PaymentMethod = Data.TaggedEnum<{
  CreditCard: { readonly number: string; readonly expiry: string }
  BankTransfer: { readonly accountNumber: string }
  Cash: {}
}>

const PaymentMethod = Data.taggedEnum<PaymentMethod>()

const describePayment: (method: PaymentMethod) => string = ???

// 期待される動作
// describePayment(PaymentMethod.CreditCard({ number: "1234", expiry: "12/25" }))
//   → "Credit card ending in 1234"
// describePayment(PaymentMethod.BankTransfer({ accountNumber: "9876" }))
//   → "Bank transfer to account 9876"
// describePayment(PaymentMethod.Cash()) → "Cash payment"
```

<details>
<summary>解答</summary>

```typescript
const describePayment: (method: PaymentMethod) => string =
  PaymentMethod.$match({
    CreditCard: ({ number }) => `Credit card ending in ${number}`,
    BankTransfer: ({ accountNumber }) =>
      `Bank transfer to account ${accountNumber}`,
    Cash: () => 'Cash payment',
  })
```

</details>

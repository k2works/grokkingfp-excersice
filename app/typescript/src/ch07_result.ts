/**
 * 第7章: Result 型と複合的なエラー処理
 *
 * Option の限界を超えて、エラー情報を保持できる Result を学びます。
 * 他のライブラリで Either と呼ばれる型にあたります。
 * また、代数的データ型（ADT）とパターンマッチングについても学習します。
 */

import { Array as Arr, Data, Option, Result, pipe } from 'effect'

// =============================================================================
// 7.1 Result の基本
// =============================================================================

/**
 * Result<A, E> は「A 型の成功値か、E 型のエラーか」を表す型です。
 * - Success: 成功（値は .success）
 * - Failure: 失敗（エラーは .failure）
 *
 * 型引数は「成功、エラー」の順です。
 */

/**
 * 安全な除算（エラーメッセージ付き）。
 *
 * @example
 * safeDivideR(10, 2) // => succeed(5)
 * safeDivideR(10, 0) // => fail("Division by zero")
 */
export const safeDivideR = (a: number, b: number): Result.Result<number, string> =>
  b === 0 ? Result.fail('Division by zero') : Result.succeed(Math.floor(a / b))

/**
 * 文字列を数値に安全に変換する（エラーメッセージ付き）。
 *
 * @example
 * parseNumberR("42") // => succeed(42)
 * parseNumberR("abc") // => fail("Cannot parse 'abc' as number")
 */
export const parseNumberR = (s: string): Result.Result<number, string> => {
  const n = parseInt(s, 10)
  return isNaN(n) ? Result.fail(`Cannot parse '${s}' as number`) : Result.succeed(n)
}

// =============================================================================
// 7.2 TV番組のパース（Result版）
// =============================================================================

/** TV番組を表すイミュータブルなインターフェース */
export interface TvShow {
  readonly title: string
  readonly start: number
  readonly end: number
}

/** TvShow を作成する */
export const createTvShow = (
  title: string,
  start: number,
  end: number
): TvShow => ({ title, start, end })

/**
 * 名前を抽出する（Result版）。
 *
 * @example
 * extractNameR("Breaking Bad (2008-2013)") // => succeed("Breaking Bad")
 * extractNameR("(2008-2013)") // => fail("Can't extract name from (2008-2013)")
 */
export const extractNameR = (rawShow: string): Result.Result<string, string> => {
  const bracketOpen = rawShow.indexOf('(')
  if (bracketOpen > 0) {
    return Result.succeed(rawShow.substring(0, bracketOpen).trim())
  }
  return Result.fail(`Can't extract name from ${rawShow}`)
}

/**
 * 開始年を抽出する（Result版）。
 *
 * @example
 * extractYearStartR("Breaking Bad (2008-2013)") // => succeed(2008)
 * extractYearStartR("(-)") // => fail("Can't extract start year from (-)")
 */
export const extractYearStartR = (rawShow: string): Result.Result<number, string> => {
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

/**
 * 終了年を抽出する（Result版）。
 *
 * @example
 * extractYearEndR("Breaking Bad (2008-2013)") // => succeed(2013)
 * extractYearEndR("(-)") // => fail("Can't extract end year from (-)")
 */
export const extractYearEndR = (rawShow: string): Result.Result<number, string> => {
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

/**
 * 単年を抽出する（Result版）。
 *
 * @example
 * extractSingleYearR("Chernobyl (2019)") // => succeed(2019)
 * extractSingleYearR("Breaking Bad (2008-2013)") // => fail("...")
 */
export const extractSingleYearR = (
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

/**
 * TV番組の文字列をパースする（Result版）。
 *
 * @example
 * parseShowR("Breaking Bad (2008-2013)")
 * // => succeed({ title: "Breaking Bad", start: 2008, end: 2013 })
 *
 * parseShowR("()")
 * // => fail("Can't extract name from ()")
 */
export const parseShowR = (rawShow: string): Result.Result<TvShow, string> =>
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

// =============================================================================
// 7.3 Result の主要操作
// =============================================================================

/**
 * Result の値を変換する（map）。
 *
 * @example
 * mapResult(succeed(5), x => x * 2) // => succeed(10)
 * mapResult(fail("error"), x => x * 2) // => fail("error")
 */
export const mapResult = <A, B, E>(
  result: Result.Result<A, E>,
  f: (a: A) => B
): Result.Result<B, E> => pipe(result, Result.map(f))

/**
 * Result を返す関数を適用する（flatMap）。
 *
 * @example
 * flatMapResult(succeed(10), x => safeDivideR(x, 2)) // => succeed(5)
 * flatMapResult(succeed(10), x => safeDivideR(x, 0)) // => fail("Division by zero")
 */
export const flatMapResult = <A, B, E>(
  result: Result.Result<A, E>,
  f: (a: A) => Result.Result<B, E>
): Result.Result<B, E> => pipe(result, Result.flatMap(f))

/**
 * 失敗の場合に代替を使用する（orElse）。
 *
 * @example
 * orElseResult(fail("error"), () => succeed(10)) // => succeed(10)
 * orElseResult(succeed(5), () => succeed(10)) // => succeed(5)
 */
export const orElseResult = <A, E>(
  result: Result.Result<A, E>,
  alternative: () => Result.Result<A, E>
): Result.Result<A, E> => pipe(result, Result.orElse(alternative))

/**
 * 失敗の場合にデフォルト値を返す（getOrElse）。
 *
 * @example
 * getOrElseResult(succeed(5), () => 0) // => 5
 * getOrElseResult(fail("error"), () => 0) // => 0
 */
export const getOrElseResult = <A, E>(
  result: Result.Result<A, E>,
  defaultValue: () => A
): A => pipe(result, Result.getOrElse(defaultValue))

// =============================================================================
// 7.4 Option から Result への変換
// =============================================================================

/**
 * Option を Result に変換する。
 * None の場合は Failure(errorValue) になる。
 *
 * @example
 * optionToResult(some(5), "no value") // => succeed(5)
 * optionToResult(none, "no value") // => fail("no value")
 */
export const optionToResult = <A, E>(
  opt: Option.Option<A>,
  errorValue: E
): Result.Result<A, E> => pipe(opt, Result.fromOption(() => errorValue))

/**
 * Result を Option に変換する。
 * 失敗の場合は None になる。
 *
 * @example
 * resultToOption(succeed(5)) // => some(5)
 * resultToOption(fail("error")) // => none
 */
export const resultToOption = <A, E>(result: Result.Result<A, E>): Option.Option<A> =>
  Result.getSuccess(result)

// =============================================================================
// 7.5 代数的データ型（ADT）- 直和型
// =============================================================================

/**
 * 音楽ジャンルを表す直和型（discriminated union）。
 */
export type MusicGenre = 'HeavyMetal' | 'Pop' | 'HardRock' | 'Grunge'

/**
 * 活動期間を表す直和型。
 * Data.taggedEnum はコンストラクタ、型ガード（$is）、
 * 網羅的なパターンマッチ（$match）を生成します。
 */
export type YearsActive = Data.TaggedEnum<{
  StillActive: { readonly since: number }
  ActiveBetween: { readonly start: number; readonly end: number }
}>

export const YearsActive = Data.taggedEnum<YearsActive>()

/** StillActive を作成する */
export const stillActive = (since: number): YearsActive =>
  YearsActive.StillActive({ since })

/** ActiveBetween を作成する */
export const activeBetween = (start: number, end: number): YearsActive =>
  YearsActive.ActiveBetween({ start, end })

/**
 * 場所を表す型。
 */
export type Location = 'US' | 'England' | 'Australia'

/**
 * アーティストを表すイミュータブルなインターフェース（直積型）。
 */
export interface Artist {
  readonly name: string
  readonly genre: MusicGenre
  readonly origin: Location
  readonly yearsActive: YearsActive
}

/** Artist を作成する */
export const createArtist = (
  name: string,
  genre: MusicGenre,
  origin: Location,
  yearsActive: YearsActive
): Artist => ({ name, genre, origin, yearsActive })

// =============================================================================
// 7.6 パターンマッチング
// =============================================================================

/**
 * アーティストが指定期間に活動していたかを判定する。
 *
 * @example
 * wasArtistActive(metallica, 1990, 2000) // => true
 */
export const wasArtistActive = (
  artist: Artist,
  yearStart: number,
  yearEnd: number
): boolean =>
  YearsActive.$match(artist.yearsActive, {
    StillActive: ({ since }) => since <= yearEnd,
    ActiveBetween: ({ start, end }) => start <= yearEnd && end >= yearStart,
  })

/**
 * アーティストの活動年数を計算する。
 *
 * @example
 * activeLength(metallica, 2024) // => 43 (1981年から活動中)
 * activeLength(ledZeppelin, 2024) // => 12 (1968-1980)
 */
export const activeLength = (artist: Artist, currentYear: number): number =>
  YearsActive.$match(artist.yearsActive, {
    StillActive: ({ since }) => currentYear - since,
    ActiveBetween: ({ start, end }) => end - start,
  })

// =============================================================================
// 7.7 検索条件のモデリング
// =============================================================================

/**
 * 検索条件を表す直和型。
 */
export type SearchCondition = Data.TaggedEnum<{
  SearchByGenre: { readonly genres: readonly MusicGenre[] }
  SearchByOrigin: { readonly locations: readonly Location[] }
  SearchByActiveYears: { readonly start: number; readonly end: number }
}>

export const SearchCondition = Data.taggedEnum<SearchCondition>()

/** SearchByGenre を作成する */
export const searchByGenre = (
  genres: readonly MusicGenre[]
): SearchCondition => SearchCondition.SearchByGenre({ genres })

/** SearchByOrigin を作成する */
export const searchByOrigin = (
  locations: readonly Location[]
): SearchCondition => SearchCondition.SearchByOrigin({ locations })

/** SearchByActiveYears を作成する */
export const searchByActiveYears = (
  start: number,
  end: number
): SearchCondition => SearchCondition.SearchByActiveYears({ start, end })

/**
 * アーティストが検索条件を満たすかを判定する。
 */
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

/**
 * 全ての検索条件を満たすアーティストを検索する。
 *
 * @example
 * searchArtists(artists, [searchByGenre(["HeavyMetal"]), searchByOrigin(["US"])])
 */
export const searchArtists = (
  artists: readonly Artist[],
  conditions: readonly SearchCondition[]
): readonly Artist[] =>
  pipe(
    artists,
    Arr.filter((artist) =>
      conditions.every((condition) => matchesCondition(artist, condition))
    )
  )

/**
 * いずれかの検索条件を満たすアーティストを検索する。
 */
export const searchArtistsAny = (
  artists: readonly Artist[],
  conditions: readonly SearchCondition[]
): readonly Artist[] =>
  pipe(
    artists,
    Arr.filter((artist) =>
      conditions.some((condition) => matchesCondition(artist, condition))
    )
  )

// =============================================================================
// 7.8 Result を使ったバリデーション
// =============================================================================

/**
 * 年齢を検証する。
 *
 * @example
 * validateAge(25) // => succeed(25)
 * validateAge(-5) // => fail("Age cannot be negative")
 * validateAge(200) // => fail("Age cannot be greater than 150")
 */
export const validateAge = (age: number): Result.Result<number, string> => {
  if (age < 0) return Result.fail('Age cannot be negative')
  if (age > 150) return Result.fail('Age cannot be greater than 150')
  return Result.succeed(age)
}

/**
 * ユーザー名を検証する。
 *
 * @example
 * validateUsername("alice") // => succeed("alice")
 * validateUsername("") // => fail("Username cannot be empty")
 * validateUsername("ab") // => fail("Username must be at least 3 characters")
 */
export const validateUsername = (username: string): Result.Result<string, string> => {
  if (username.length === 0) return Result.fail('Username cannot be empty')
  if (username.length < 3)
    return Result.fail('Username must be at least 3 characters')
  return Result.succeed(username)
}

/**
 * メールアドレスを検証する。
 *
 * @example
 * validateEmail("alice@example.com") // => succeed("alice@example.com")
 * validateEmail("invalid") // => fail("Invalid email format")
 */
export const validateEmail = (email: string): Result.Result<string, string> => {
  const emailRegex = /^[^\s@]+@[^\s@]+\.[^\s@]+$/
  if (!emailRegex.test(email)) return Result.fail('Invalid email format')
  return Result.succeed(email)
}

/** ユーザーを表すインターフェース */
export interface User {
  readonly username: string
  readonly email: string
  readonly age: number
}

/**
 * ユーザー入力を検証してユーザーを作成する。
 *
 * @example
 * validateUser("alice", "alice@example.com", 25)
 * // => succeed({ username: "alice", email: "alice@example.com", age: 25 })
 */
export const validateUser = (
  username: string,
  email: string,
  age: number
): Result.Result<User, string> =>
  Result.all({
    username: validateUsername(username),
    email: validateEmail(email),
    age: validateAge(age),
  })

// =============================================================================
// 7.9 Result と Array の組み合わせ
// =============================================================================

/**
 * 配列の全要素に Result を返す関数を適用し、
 * 全て成功 の場合のみ結果を返す（traverse）。
 *
 * @example
 * traverseArrayR(["1", "2", "3"], parseNumberR) // => succeed([1, 2, 3])
 * traverseArrayR(["1", "abc", "3"], parseNumberR) // => fail("Cannot parse 'abc' as number")
 */
export const traverseArrayR = <A, B, E>(
  arr: readonly A[],
  f: (a: A) => Result.Result<B, E>
): Result.Result<readonly B[], E> => Result.all(arr.map((a) => f(a)))

/**
 * 配列の全要素に Result を返す関数を適用し、
 * 成功した要素のみを収集する（Best-effort）。
 *
 * @example
 * collectSuccesses(["1", "abc", "3"], parseNumberR) // => [1, 3]
 */
export const collectSuccesses = <A, B, E>(
  arr: readonly A[],
  f: (a: A) => Result.Result<B, E>
): readonly B[] =>
  pipe(
    arr,
    Arr.map((a) => Result.getSuccess(f(a))),
    Arr.getSomes
  )

// =============================================================================
// 7.10 支払い方法の例（ADT）
// =============================================================================

/**
 * 支払い方法を表す直和型。
 */
export type PaymentMethod = Data.TaggedEnum<{
  CreditCard: { readonly number: string; readonly expiry: string }
  BankTransfer: { readonly accountNumber: string }
  Cash: {}
}>

export const PaymentMethod = Data.taggedEnum<PaymentMethod>()

/** CreditCard を作成する */
export const creditCard = (number: string, expiry: string): PaymentMethod =>
  PaymentMethod.CreditCard({ number, expiry })

/** BankTransfer を作成する */
export const bankTransfer = (accountNumber: string): PaymentMethod =>
  PaymentMethod.BankTransfer({ accountNumber })

/** Cash を作成する */
export const cash = (): PaymentMethod => PaymentMethod.Cash()

/**
 * 支払い方法の説明を生成する。
 *
 * @example
 * describePayment(creditCard("1234", "12/25")) // => "Credit card ending in 1234"
 * describePayment(bankTransfer("9876")) // => "Bank transfer to account 9876"
 * describePayment(cash()) // => "Cash payment"
 */
export const describePayment: (method: PaymentMethod) => string =
  PaymentMethod.$match({
    CreditCard: ({ number }) => `Credit card ending in ${number}`,
    BankTransfer: ({ accountNumber }) =>
      `Bank transfer to account ${accountNumber}`,
    Cash: () => 'Cash payment',
  })

// =============================================================================
// 7.11 サンプルデータ
// =============================================================================

/** サンプルアーティストデータ */
export const sampleArtists: readonly Artist[] = [
  createArtist('Metallica', 'HeavyMetal', 'US', stillActive(1981)),
  createArtist('Led Zeppelin', 'HardRock', 'England', activeBetween(1968, 1980)),
  createArtist('Bee Gees', 'Pop', 'Australia', activeBetween(1958, 2003)),
]

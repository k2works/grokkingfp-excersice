/**
 * Chapter 11 & 12: 実践的なアプリケーション構築とテスト
 *
 * TravelGuide アプリケーションを通して次を学びます。
 * - Brand によるドメインモデリング
 * - Context.Service と Layer による依存性注入
 * - Scope によるリソース管理
 * - Ref を使ったキャッシュ
 * - SearchReport による可観測性
 * - テスト戦略
 */

import {
  Array as Arr,
  Brand,
  Context,
  Data,
  Effect,
  Layer,
  Option,
  Order,
  Ref,
  Result,
  Scope,
  pipe,
} from 'effect'

// =============================================================================
// 11.1 Domain Model - Branded Types
// =============================================================================

/**
 * LocationId - 型安全な場所の識別子
 */
export type LocationId = string & Brand.Brand<'LocationId'>

export const LocationId = Brand.nominal<LocationId>()

export interface Location {
  readonly id: LocationId
  readonly name: string
  readonly population: number
}

export const createLocation = (
  id: string,
  name: string,
  population: number
): Location => ({ id: LocationId(id), name, population })

export interface Attraction {
  readonly name: string
  readonly description: Option.Option<string>
  readonly location: Location
}

export const createAttraction = (
  name: string,
  description: Option.Option<string>,
  location: Location
): Attraction => ({ name, description, location })

export interface MusicArtist {
  readonly name: string
  readonly genre: Option.Option<string>
}

export const createMusicArtist = (
  name: string,
  genre: Option.Option<string> = Option.none()
): MusicArtist => ({ name, genre })

export interface Movie {
  readonly name: string
  readonly year: Option.Option<number>
}

export const createMovie = (
  name: string,
  year: Option.Option<number> = Option.none()
): Movie => ({ name, year })

export interface Hotel {
  readonly name: string
  readonly rating: number
  readonly location: Location
}

export const createHotel = (
  name: string,
  rating: number,
  location: Location
): Hotel => ({ name, rating, location })

// =============================================================================
// 11.2 SearchReport - 可観測性とテスト容易性
// =============================================================================

export interface SearchReport {
  readonly attractionsSearched: number
  readonly artistsFound: number
  readonly moviesFound: number
  readonly errors: readonly string[]
}

export const createSearchReport = (
  attractionsSearched: number = 0,
  artistsFound: number = 0,
  moviesFound: number = 0,
  errors: readonly string[] = []
): SearchReport => ({
  attractionsSearched,
  artistsFound,
  moviesFound,
  errors,
})

export const emptySearchReport: SearchReport = createSearchReport()

export const combineSearchReports = (
  a: SearchReport,
  b: SearchReport
): SearchReport => ({
  attractionsSearched: a.attractionsSearched + b.attractionsSearched,
  artistsFound: a.artistsFound + b.artistsFound,
  moviesFound: a.moviesFound + b.moviesFound,
  errors: [...a.errors, ...b.errors],
})

export interface TravelGuide {
  readonly attraction: Attraction
  readonly subjects: readonly string[]
  readonly searchReport: SearchReport
}

export const createTravelGuide = (
  attraction: Attraction,
  subjects: readonly string[],
  searchReport: SearchReport
): TravelGuide => ({ attraction, subjects, searchReport })

// =============================================================================
// 11.3 Attraction Ordering
// =============================================================================

export type AttractionOrdering = 'ByName' | 'ByLocationPopulation'

export const ByName: AttractionOrdering = 'ByName'
export const ByLocationPopulation: AttractionOrdering = 'ByLocationPopulation'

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

// =============================================================================
// 11.4 DataAccess サービス
// =============================================================================

/** データソースへのアクセスが失敗したことを表すエラー */
export class DataAccessError extends Data.TaggedError('DataAccessError')<{
  readonly message: string
}> {}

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

/**
 * DataAccess サービス。
 * 利用側は `yield* DataAccess` で実装を受け取り、
 * 実装は Layer として外から提供する。
 */
export class DataAccess extends Context.Service<DataAccess, DataAccessShape>()(
  'grokkingfp/DataAccess'
) {}

// =============================================================================
// 11.5 リソース管理
// =============================================================================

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

// =============================================================================
// 11.6 Ref ベースのキャッシュ
// =============================================================================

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

export const makeCacheRef = <K, V>(): Effect.Effect<CacheRef<K, V>> =>
  Effect.gen(function* () {
    const ref = yield* Ref.make<ReadonlyMap<K, V>>(new Map())

    const get = (key: K) =>
      Ref.get(ref).pipe(
        Effect.map((map) =>
          map.has(key) ? Option.some(map.get(key) as V) : Option.none()
        )
      )

    const set = (key: K, value: V) =>
      Ref.update(ref, (map) => new Map(map).set(key, value))

    const getOrCompute = <E, R>(key: K, compute: Effect.Effect<V, E, R>) =>
      get(key).pipe(
        Effect.flatMap(
          Option.match({
            onNone: () => compute.pipe(Effect.tap((value) => set(key, value))),
            onSome: (value) => Effect.succeed(value),
          })
        )
      )

    return {
      get,
      set,
      getOrCompute,
      clear: Ref.set(ref, new Map()),
      size: Ref.get(ref).pipe(Effect.map((map) => map.size)),
    }
  })

/** DataAccess にキャッシュを追加する。 */
export const cachedDataAccess = (
  dataAccess: DataAccessShape
): Effect.Effect<DataAccessShape> =>
  Effect.gen(function* () {
    const attractions = yield* makeCacheRef<string, readonly Attraction[]>()
    const artists = yield* makeCacheRef<string, readonly MusicArtist[]>()
    const movies = yield* makeCacheRef<string, readonly Movie[]>()
    const hotels = yield* makeCacheRef<string, readonly Hotel[]>()

    return {
      findAttractions: (name, ordering, limit) =>
        attractions.getOrCompute(
          JSON.stringify([name, ordering, limit]),
          dataAccess.findAttractions(name, ordering, limit)
        ),
      findArtistsFromLocation: (locationId, limit) =>
        artists.getOrCompute(
          JSON.stringify([locationId, limit]),
          dataAccess.findArtistsFromLocation(locationId, limit)
        ),
      findMoviesAboutLocation: (locationId, limit) =>
        movies.getOrCompute(
          JSON.stringify([locationId, limit]),
          dataAccess.findMoviesAboutLocation(locationId, limit)
        ),
      findHotelsNearLocation: (locationId, limit) =>
        hotels.getOrCompute(
          JSON.stringify([locationId, limit]),
          dataAccess.findHotelsNearLocation(locationId, limit)
        ),
    }
  })

/** 下位の DataAccess をキャッシュ付きに差し替える Layer。 */
export const cachedDataAccessLayer: Layer.Layer<DataAccess, never, DataAccess> =
  Layer.effect(DataAccess, Effect.flatMap(DataAccess, cachedDataAccess))

// =============================================================================
// 11.7 TravelGuide アプリケーションロジック
// =============================================================================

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

export type TravelGuideWithHotels = TravelGuide & {
  readonly hotels: readonly Hotel[]
}

/** ホテル情報付きの TravelGuide を作成する。 */
export const travelGuideWithHotels = (
  attractionName: string,
  hotelLimit: number = 3
): Effect.Effect<Option.Option<TravelGuideWithHotels>, never, DataAccess> =>
  Effect.gen(function* () {
    const data = yield* DataAccess
    const found = yield* travelGuide(attractionName)
    if (Option.isNone(found)) {
      return Option.none()
    }
    const guide = found.value
    const hotels = itemsAndErrors(
      yield* Effect.result(
        data.findHotelsNearLocation(guide.attraction.location.id, hotelLimit)
      )
    )
    return Option.some({
      ...guide,
      hotels: hotels.items,
      searchReport: combineSearchReports(
        guide.searchReport,
        createSearchReport(0, 0, 0, hotels.errors)
      ),
    })
  })

// =============================================================================
// 11.8 テスト用 DataAccess（スタブ）
// =============================================================================

export interface TestDataConfig {
  readonly attractions?: readonly Attraction[]
  readonly artists?: readonly MusicArtist[]
  readonly movies?: readonly Movie[]
  readonly hotels?: readonly Hotel[]
  readonly artistsError?: string
  readonly moviesError?: string
  readonly hotelsError?: string
}

const stubbed = <A>(
  items: readonly A[],
  limit: number,
  error: string | undefined
): Effect.Effect<readonly A[], DataAccessError> =>
  error === undefined
    ? Effect.succeed(items.slice(0, limit))
    : Effect.fail(new DataAccessError({ message: error }))

export const createTestDataAccess = (
  config: TestDataConfig = {}
): DataAccessShape => {
  const { attractions = [], artists = [], movies = [], hotels = [] } = config

  return {
    findAttractions: (name, ordering, limit) =>
      Effect.sync(() =>
        pipe(
          attractions.filter((a) =>
            a.name.toLowerCase().includes(name.toLowerCase())
          ),
          Arr.sort(attractionOrder(ordering)),
          Arr.take(limit)
        )
      ),
    findArtistsFromLocation: (_locationId, limit) =>
      stubbed(artists, limit, config.artistsError),
    findMoviesAboutLocation: (_locationId, limit) =>
      stubbed(movies, limit, config.moviesError),
    findHotelsNearLocation: (_locationId, limit) =>
      stubbed(hotels, limit, config.hotelsError),
  }
}

/** テスト用の実装を提供する Layer。 */
export const testDataAccessLayer = (
  config: TestDataConfig = {}
): Layer.Layer<DataAccess> =>
  Layer.succeed(DataAccess, createTestDataAccess(config))

// =============================================================================
// 12.1 Location Filtering Example
// =============================================================================

export const filterPopularLocations = (
  locations: readonly Location[],
  minPopulation: number
): readonly Location[] => locations.filter((l) => l.population >= minPopulation)

export const sortLocationsByPopulation = (
  locations: readonly Location[]
): readonly Location[] =>
  Arr.sort(
    locations,
    Order.flip(Order.mapInput(Order.Number, (l: Location) => l.population))
  )

export const topPopularLocations = (
  locations: readonly Location[],
  n: number
): readonly Location[] =>
  pipe(locations, sortLocationsByPopulation, Arr.take(n))

// =============================================================================
// 12.2 Validation Helpers
// =============================================================================

export const validateAttractionName = (
  name: string
): Result.Result<string, string> =>
  name.trim().length > 0
    ? Result.succeed(name.trim())
    : Result.fail('Attraction name cannot be empty')

export const validateLimit = (limit: number): Result.Result<number, string> =>
  limit > 0 ? Result.succeed(limit) : Result.fail('Limit must be positive')

export const validatePopulation = (
  population: number
): Result.Result<number, string> =>
  population >= 0
    ? Result.succeed(population)
    : Result.fail('Population cannot be negative')

export const validateRating = (rating: number): Result.Result<number, string> =>
  rating >= 0 && rating <= 5
    ? Result.succeed(rating)
    : Result.fail('Rating must be between 0 and 5')

// =============================================================================
// 12.3 Sample Data
// =============================================================================

export const sampleLocation1: Location = createLocation('Q90', 'Paris', 2161000)
export const sampleLocation2: Location = createLocation('Q84', 'London', 8982000)
export const sampleLocation3: Location = createLocation(
  'Q60',
  'New York City',
  8336817
)

export const sampleAttraction1: Attraction = createAttraction(
  'Eiffel Tower',
  Option.some('Iconic iron lattice tower on the Champ de Mars'),
  sampleLocation1
)

export const sampleAttraction2: Attraction = createAttraction(
  'Big Ben',
  Option.some('Famous clock tower at the north end of the Palace of Westminster'),
  sampleLocation2
)

export const sampleAttraction3: Attraction = createAttraction(
  'Statue of Liberty',
  Option.some('Colossal neoclassical sculpture on Liberty Island'),
  sampleLocation3
)

export const sampleArtist1: MusicArtist = createMusicArtist(
  'Édith Piaf',
  Option.some('Chanson')
)
export const sampleArtist2: MusicArtist = createMusicArtist(
  'The Beatles',
  Option.some('Rock')
)
export const sampleArtist3: MusicArtist = createMusicArtist(
  'Jay-Z',
  Option.some('Hip hop')
)

export const sampleMovie1: Movie = createMovie(
  'Midnight in Paris',
  Option.some(2011)
)
export const sampleMovie2: Movie = createMovie(
  'Love Actually',
  Option.some(2003)
)
export const sampleMovie3: Movie = createMovie(
  'Home Alone 2',
  Option.some(1992)
)

export const sampleHotel1: Hotel = createHotel(
  'Hôtel Plaza Athénée',
  4.8,
  sampleLocation1
)
export const sampleHotel2: Hotel = createHotel('The Ritz', 4.9, sampleLocation2)
export const sampleHotel3: Hotel = createHotel('The Plaza', 4.7, sampleLocation3)

export const sampleDataConfig: TestDataConfig = {
  attractions: [sampleAttraction1, sampleAttraction2, sampleAttraction3],
  artists: [sampleArtist1, sampleArtist2, sampleArtist3],
  movies: [sampleMovie1, sampleMovie2, sampleMovie3],
  hotels: [sampleHotel1, sampleHotel2, sampleHotel3],
}

export const sampleDataAccessLayer: Layer.Layer<DataAccess> =
  testDataAccessLayer(sampleDataConfig)

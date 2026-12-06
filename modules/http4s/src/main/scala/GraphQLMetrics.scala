// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// Copyright (c) 2016-2025 Grackle Contributors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//   http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

package grackle.http4s

import java.util.concurrent.TimeUnit

import scala.concurrent.duration.FiniteDuration

import cats.{Applicative, Monad}
import cats.syntax.all.*
import org.typelevel.otel4s.metrics.{
  BucketBoundaries,
  Histogram,
  MeasurementValue,
  Meter,
  UpDownCounter
}

/**
 * GraphQL server metrics of semantic-conventions#3515, recorded by `OperationTrace`.
 *
 * `request.duration` matches the duration of the root span of the same request.
 *
 * Attributes are low-cardinality only: `graphql.operation.type` and `error.type`.
 */
private[http4s] final class GraphQLMetrics[F[_]](
    val requestDuration: Histogram[F, FiniteDuration],
    val requestActive: UpDownCounter[F, Long],
    val errorCount: Histogram[F, Long]
)

private[http4s] object GraphQLMetrics {

  // Records durations in seconds, the unit of `request.duration`.
  private implicit val durationMeasurement: MeasurementValue[FiniteDuration] =
    MeasurementValue[Double].contramap(_.toUnit(TimeUnit.SECONDS))

  // Boundaries from the HTTP conventions, plus a long tail for subscriptions.
  val DurationBoundaries: BucketBoundaries =
    BucketBoundaries(0.005, 0.01, 0.025, 0.05, 0.075, 0.1, 0.25, 0.5, 0.75, 1, 2.5, 5, 7.5, 10,
      30, 60, 300, 1800, 3600)

  val ErrorCountBoundaries: BucketBoundaries =
    BucketBoundaries(0, 1, 2, 3, 5, 10, 25, 50, 100)

  def apply[F[_]: Monad](implicit M: Meter[F]): F[GraphQLMetrics[F]] =
    (
      M.histogram[FiniteDuration]("graphql.server.request.duration")
        .withUnit("s")
        .withDescription("Duration of GraphQL server requests.")
        .withExplicitBucketBoundaries(DurationBoundaries)
        .create,
      M.upDownCounter[Long]("graphql.server.request.active")
        .withUnit("{request}")
        .withDescription("Number of active GraphQL server requests.")
        .create,
      M.histogram[Long]("graphql.server.response.error_count")
        .withUnit("{error}")
        .withDescription("Number of errors in a GraphQL response.")
        .withExplicitBucketBoundaries(ErrorCountBoundaries)
        .create
    ).mapN(new GraphQLMetrics(_, _, _))

  /**
   * Metrics that record nothing.
   */
  def noop[F[_]: Applicative]: GraphQLMetrics[F] =
    new GraphQLMetrics(Histogram.noop, UpDownCounter.noop, Histogram.noop)

}

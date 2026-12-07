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

import scala.concurrent.duration.FiniteDuration

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.opentelemetry.sdk.trace.data.SpanData
import org.typelevel.otel4s.context.LocalProvider
import org.typelevel.otel4s.oteljava.context.Context
import org.typelevel.otel4s.oteljava.testkit.trace.TracesTestkit
import org.typelevel.otel4s.trace.Tracer

import grackle.Mapping
import grackle.QueryCompiler.IntrospectionLevel

/**
 * Service with no-op metrics and no mapping validation, for suites that do not test metrics.
 */
object TestService {
  def apply(mapping: Mapping[IO])(implicit tracer: Tracer[IO]): GraphQLService[IO] =
    new GraphQLService[IO](mapping, GraphQLMetrics.noop)

  private def tracesTestkit: Resource[IO, TracesTestkit[IO]] = {
    implicit val localProvider: LocalProvider[IO, Context] =
      LocalProvider.fromLiftIO[IO, Context]
    TracesTestkit.inMemory[IO]()
  }

  /**
   * Runs `use` with an in-memory tracer. Returns the spans that finished.
   */
  def finishedSpans(use: Tracer[IO] => IO[Any]): IO[List[SpanData]] =
    tracesTestkit.use(tk => tk.tracerProvider.get("test").flatMap(use) >> tk.finishedSpans)

  /**
   * Compiles and runs a document in one request, as the web socket does. Subscriptions run to
   * their end.
   */
  def run(
      service: GraphQLService[IO],
      document: String,
      operationName: Option[String] = None,
      slowQueryAfter: Option[FiniteDuration] = RoutesConfig.DefaultSlowQueryAfter.some
  ): IO[Unit] =
    service.request(RequestContext.empty, document, operationName) { trace =>
      service
        .parse(trace, None, IntrospectionLevel.Full)
        .flatMap(_.toOption.traverse_(service.events(trace, _, slowQueryAfter).compile.drain))
    }
}

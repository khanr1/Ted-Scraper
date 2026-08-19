package io.github.khanr1.tedscraper
package repositories

import fs2.Stream

// The network only: find notices matching a query, fetch one's raw XML. No storage decisions, no
// parsing — those belong to NoticeArchive and its implementations, not here.
trait TedClient[F[_]] {
  def search(query: String): Stream[F, String] // yields publication-numbers
  def fetchXml(
      publicationNumber: String
  ): F[String] // raw XML body for one notice
}

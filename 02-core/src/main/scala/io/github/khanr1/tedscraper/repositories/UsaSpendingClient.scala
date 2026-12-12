package io.github.khanr1.tedscraper
package repositories

import fs2.Stream

/** An award found by a search: its id and the date of its latest modification (`yyyy-mm-dd`,
  * possibly followed by a time; empty when the search does not give one).
  */
final case class UsAwardRef(awardId: String, lastModified: String)

// The network only, like TedClient: find the contracts matching some keywords, fetch one award's
// raw record. Storage and decoding belong to UsAwardArchive.
trait UsaSpendingClient[F[_]] {

  /** Federal contracts whose record contains any of `keywords`. */
  def search(keywords: List[String]): Stream[F, UsAwardRef]

  /** The raw JSON record of one award. */
  def fetchAward(awardId: String): F[String]
}

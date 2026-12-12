package io.github.khanr1.tedscraper
package repositories

import fs2.Stream

/** An award found by a search: its id and the date of its latest modification (`yyyy-mm-dd`,
  * possibly followed by a time; empty when the search does not give one).
  */
final case class UsAwardRef(awardId: String, lastModified: String)

/** A subaward found by a search: the row as served, and the prime award it was made under. */
final case class UsSubawardRow(primeAwardId: String, rawJson: String)

// The network only, like TedClient: find the awards matching some keywords, fetch one award's
// raw record. Storage and decoding belong to the archives.
trait UsaSpendingClient[F[_]] {

  /** Federal contracts whose record contains any of `keywords`. */
  def search(keywords: List[String]): Stream[F, UsAwardRef]

  /** Federal grants whose record contains any of `keywords`. */
  def searchGrants(keywords: List[String]): Stream[F, UsAwardRef]

  /** Subawards — under contracts and under grants — whose record contains any of `keywords`. */
  def searchSubawards(keywords: List[String]): Stream[F, UsSubawardRow]

  /** The raw JSON record of one award, contract or grant. */
  def fetchAward(awardId: String): F[String]
}

package io.github.khanr1.tedscraper
package repositories

// Permanent storage — kept separate from TedClient so the two can vary independently (a local
// folder today; a database later would be a drop-in replacement here without touching TedClient
// or TedSyncService). Speaks in terms of TedNotice, not raw bytes, so "how notices are stored" and
// "how XML becomes a domain notice" both stay hidden behind whichever implementation is active.
trait NoticeArchive[F[_]] {
  def get(
      publicationNumber: String
  ): F[Option[TedNotice]] // Some = already have it, parsed
  def save(
      publicationNumber: String,
      rawXml: String
  ): F[TedNotice] // persist, then return it parsed
}

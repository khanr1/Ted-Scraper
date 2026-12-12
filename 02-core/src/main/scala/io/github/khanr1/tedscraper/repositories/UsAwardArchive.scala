package io.github.khanr1.tedscraper
package repositories

import fs2.Stream

import io.github.khanr1.tedscraper.usaspending.UsAward

// Storage of US awards, kept apart from UsaSpendingClient for the same reason NoticeArchive is
// kept apart from TedClient. Speaks in UsAward, so how a record is stored and how its JSON becomes
// a UsAward stay behind the implementation.
trait UsAwardArchive[F[_]] {
  def get(awardId: String): F[Option[UsAward]] // Some = archived and readable
  def save(awardId: String, rawJson: String): F[UsAward] // store (replacing), then return it decoded
  def all: Stream[F, UsAward] // every archived award
}

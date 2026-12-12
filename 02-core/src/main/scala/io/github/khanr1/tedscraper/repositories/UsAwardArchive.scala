package io.github.khanr1.tedscraper
package repositories

import fs2.Stream

import io.github.khanr1.tedscraper.usaspending.{UsAward, UsGrant, UsSubaward}

// Storage of the award records of USAspending, kept apart from UsaSpendingClient for the same
// reason NoticeArchive is kept apart from TedClient. Speaks in the domain type, so how a record
// is stored and how its JSON is decoded stay behind the implementation.
trait UsRecordArchive[F[_], A] {
  def get(awardId: String): F[Option[A]] // Some = archived and readable
  def save(awardId: String, rawJson: String): F[A] // store (replacing), then return it decoded
  def all: Stream[F, A] // every archived record
}

type UsAwardArchive[F[_]] = UsRecordArchive[F, UsAward] // contracts
type UsGrantArchive[F[_]] = UsRecordArchive[F, UsGrant] // grants

// Subawards have no record of their own to fetch: what is known of them is the rows a search
// returned. They are stored by prime award, all the rows of one prime together.
trait UsSubawardArchive[F[_]] {
  // Replace what is stored for this prime award by `rawRows`, and return them decoded.
  def save(primeAwardId: String, rawRows: List[String]): F[List[UsSubaward]]
  def all: Stream[F, UsSubaward] // every archived subaward
}

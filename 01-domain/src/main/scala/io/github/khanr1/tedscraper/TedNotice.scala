package io.github.khanr1.tedscraper

// Unifies the three otherwise-unrelated per-format domain notices into one type, so a single
// stream (e.g. TedSyncService.notices) can emit "a notice" regardless of which format it came from.
sealed trait TedNotice
object TedNotice:
  case class R208(notice: r208.Notice) extends TedNotice
  case class R209(notice: r209.Notice) extends TedNotice
  case class EForms(notice: eforms.NoticeForm) extends TedNotice

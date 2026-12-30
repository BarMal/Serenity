package com.serenity.state.models

/** What the outline lists (#3225): the document being edited, or the whole book its `manuscript.conf` makes it part of.
  */
enum OutlineScope:
  case Document, Book

  def toggled: OutlineScope =
    this match
      case Document => Book
      case Book     => Document

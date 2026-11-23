package ch.jevans.sc4menu.ui

import java.util.concurrent.atomic.AtomicLong

final class ExportPreviewRefreshGate:
  private val currentGeneration = AtomicLong()

  def next(): Long =
    currentGeneration.incrementAndGet()

  def invalidate(): Unit =
    currentGeneration.incrementAndGet()

  def isCurrent(generation: Long): Boolean =
    currentGeneration.get() == generation

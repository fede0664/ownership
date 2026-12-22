package ownership.test

import language.experimental.captureChecking

import scala.collection.mutable.ListBuffer

import ownership.*

/** A value with a destructor that records when it is dropped. */
final class Noisy(name: String, log: ListBuffer[String]) extends Drop:
  def drop(): Unit = log += name

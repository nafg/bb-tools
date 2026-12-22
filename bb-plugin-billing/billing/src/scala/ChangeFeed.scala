package billing

import bbplugin.BbApi
import billingcore.{BillingEvent, Change, WireJs}

/** Where every write says what it changed, so that pages read again only what the changes touch. */
final class ChangeFeed(bb: BbApi):
  def apply(changes: Change*): Unit =
    if changes.nonEmpty then bb.realtime.publish("billing", WireJs.toJs(BillingEvent.Changed(changes.toVector).encode))

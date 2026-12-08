#include "PowerMonitor.h"

PowerMonitor::Verdict PowerMonitor::end_tx (QString const& band, int peak_mw)
{
  double base = baseline_mw_.value (band, 0.);
  if (base <= 0.)
    {
      // First reading on this band sets the baseline. A zero reading is
      // treated as "rig does not report power" rather than as an alarm.
      if (peak_mw > 0) baseline_mw_.insert (band, peak_mw);
      return Verdict::NoData;
    }
  if (peak_mw < low_fraction_ * base)
    {
      ++streak_;
      return streak_ >= trip_count_ ? Verdict::Tripped : Verdict::Low;
    }
  streak_ = 0;
  // Track slow changes (power knob, battery) with a light moving average.
  baseline_mw_.insert (band, 0.8 * base + 0.2 * peak_mw);
  return Verdict::Ok;
}

// Watches the rig's reported RF output (Hamlib RFPOWER_METER_WATTS, which on
// an Elecraft KX2/KX3 is the PO; reading) across transmissions and flags a
// sustained drop, which on a QRP portable rig usually means a high SWR
// fold-back (antenna problem) or a sagging battery.
//
// Pure logic with no GUI dependency so it can be unit tested.

#ifndef POWER_MONITOR_H
#define POWER_MONITOR_H

#include <QHash>
#include <QString>

class PowerMonitor
{
public:
  enum class Verdict {
    NoData,   // no baseline yet for this band (rig may not report power)
    Ok,       // output is near the band's baseline
    Low,      // this TX was low, but not enough in a row to act on
    Tripped   // output has been low for `trip_count` TXs in a row
  };

  explicit PowerMonitor (double low_fraction = 0.5, int trip_count = 3)
    : low_fraction_ {low_fraction}, trip_count_ {trip_count} {}

  // Call once at the end of each (non-TUNE) transmission with the peak
  // output seen during it, in milliwatts.
  Verdict end_tx (QString const& band, int peak_mw);

  // Forget the low-output streak (for example after the operator re-arms TX).
  void clear_streak () { streak_ = 0; }
  // Forget everything (for example after a power setting change).
  void reset () { baseline_mw_.clear (); streak_ = 0; }

  double baseline_mw (QString const& band) const { return baseline_mw_.value (band, 0.); }
  int streak () const { return streak_; }

private:
  double low_fraction_;
  int trip_count_;
  QHash<QString, double> baseline_mw_;
  int streak_ = 0;
};

#endif

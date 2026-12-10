// US amateur (FCC Part 97) transmit-permission checks for digital modes.
//
// Pure functions with no Qt GUI dependency so they can be unit tested.
//
// What this covers:
//   * License-class privileges for RTTY/data emissions (97.301, 97.305).
//   * 60 m channelization (97.303(h)): the signal must sit inside one of
//     the five 2.8 kHz channels.
//   * Automatic-control rules for data stations (97.221):
//       - (b) full automatic control: 6 m and shorter, plus the listed HF
//         sub-bands.
//       - (c) elsewhere on HF: automatic control only while responding to
//         interrogation by a station under local or remote control, with a
//         bandwidth of 500 Hz or less, and never on the 60 m channels.
//
// What it does NOT cover (operator responsibility):
//   * Power limits (e.g. 200 W PEP on 30 m, 100 W ERP on 60 m).
//   * Whether the other station is itself under local/remote control.
//   * Non-US licenses or reciprocal operating rules.
//
// Band edges are as published in 47 CFR 97.301/97.305. Keep this table in
// sync if the FCC changes them.

#ifndef FCC_COMPLIANCE_H
#define FCC_COMPLIANCE_H

#include <QString>
#include <QtGlobal>

namespace FccCompliance
{
  enum class LicenseClass { NotEnforced = 0, Technician, General, Advanced, Extra };

  enum class AutoControl {
    Full,            // 97.221(b): automatic control allowed for data
    RespondingOnly,  // 97.221(c): only when answering a locally/remotely controlled station
    Prohibited       // 60 m channels, or outside the amateur bands
  };

  struct Result {
    bool allowed = true;
    QString reason;  // human-readable when !allowed
  };

  // Occupied bandwidth in Hz for a JTDX TX mode name. Conservative values.
  int occupied_bandwidth_hz (QString const& mode);

  // Checks that the whole signal [low_hz, high_hz] is inside a segment where
  // the given license class may transmit RTTY/data.
  Result check_privileges (qint64 low_hz, qint64 high_hz, LicenseClass license);

  // Classifies a frequency for automatic control under 97.221.
  AutoControl automatic_control (qint64 low_hz, qint64 high_hz);

  // Full check for one transmission.
  //   dial_hz        - rig dial (suppressed carrier) frequency
  //   audio_hz       - TX audio offset (lowest tone)
  //   mode           - JTDX TX mode name ("FT8", "FT4", "JT65", ...)
  //   tune           - true for a TUNE carrier (single tone)
  //   automatic      - true when the station is operating under automatic
  //                    control (passive/unattended mode)
  //   is_cq          - true when the message is an unsolicited CQ
  Result check_transmission (qint64 dial_hz, int audio_hz, QString const& mode,
                             bool tune, bool automatic, bool is_cq,
                             LicenseClass license);

  // A dial frequency near dial_hz (same band, within 200 kHz) where an
  // unattended tune carrier is allowed: the middle of a 97.221(b) segment that
  // the license covers. 0 if the band has none.
  qint64 auto_control_tune_frequency (qint64 dial_hz, LicenseClass license);

  QString license_name (LicenseClass license);
}

#endif

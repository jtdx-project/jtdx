#include "FccCompliance.h"

namespace FccCompliance
{
namespace
{
  // RTTY/data segments (Hz). min_class is the lowest class allowed; a few
  // bands have a lower edge that depends on class (Extra-only bottom 25 kHz).
  struct Segment {
    qint64 low;
    qint64 high;
    LicenseClass min_class;
    char const * band;
  };

  // Ordered by frequency. Where Extra gets an extra 25 kHz at the bottom
  // of a band, the Extra-only slice is its own row.
  Segment const kDataSegments[] = {
    {   135700LL,    137800LL, LicenseClass::General,    "2200m"},
    {   472000LL,    479000LL, LicenseClass::General,    "630m"},
    {  1800000LL,   2000000LL, LicenseClass::General,    "160m"},
    {  3500000LL,   3525000LL, LicenseClass::Extra,      "80m"},
    {  3525000LL,   3600000LL, LicenseClass::General,    "80m"},
    {  7000000LL,   7025000LL, LicenseClass::Extra,      "40m"},
    {  7025000LL,   7125000LL, LicenseClass::General,    "40m"},
    { 10100000LL,  10150000LL, LicenseClass::General,    "30m"},
    { 14000000LL,  14025000LL, LicenseClass::Extra,      "20m"},
    { 14025000LL,  14150000LL, LicenseClass::General,    "20m"},
    { 18068000LL,  18110000LL, LicenseClass::General,    "17m"},
    { 21000000LL,  21025000LL, LicenseClass::Extra,      "15m"},
    { 21025000LL,  21200000LL, LicenseClass::General,    "15m"},
    { 24890000LL,  24930000LL, LicenseClass::General,    "12m"},
    { 28000000LL,  28300000LL, LicenseClass::Technician, "10m"},
    { 50100000LL,  54000000LL, LicenseClass::Technician, "6m"},
    {144100000LL, 148000000LL, LicenseClass::Technician, "2m"},
    {222000000LL, 225000000LL, LicenseClass::Technician, "1.25m"},
    {420000000LL, 450000000LL, LicenseClass::Technician, "70cm"},
    {902000000LL, 928000000LL, LicenseClass::Technician, "33cm"},
    {1240000000LL, 1300000000LL, LicenseClass::Technician, "23cm"},
  };

  // 60 m channel centers (Hz), 2.8 kHz wide (97.303(h)). General and up.
  qint64 const k60mCenters[] = {5332000LL, 5348000LL, 5358500LL, 5373000LL, 5405000LL};
  qint64 const k60mHalfWidth = 1400LL;

  // 97.221(b) HF segments where data stations may be automatically controlled.
  struct Range { qint64 low; qint64 high; };
  Range const kAutoSegments[] = {
    { 3585000LL,  3600000LL},
    { 7100000LL,  7105000LL},
    {10140000LL, 10150000LL},
    {14095000LL, 14099500LL},
    {14100500LL, 14112000LL},
    {18105000LL, 18110000LL},
    {21090000LL, 21100000LL},
    {24925000LL, 24930000LL},
    {28120000LL, 28189000LL},
  };

  bool in_60m_channel (qint64 low_hz, qint64 high_hz)
  {
    for (qint64 c : k60mCenters) {
      if (low_hz >= c - k60mHalfWidth && high_hz <= c + k60mHalfWidth) return true;
    }
    return false;
  }

  bool near_60m (qint64 low_hz, qint64 high_hz)
  {
    return high_hz >= 5330000LL && low_hz <= 5407000LL;
  }

  QString khz (qint64 hz) { return QString::number (hz / 1000.0, 'f', 3) + " kHz"; }
}

QString license_name (LicenseClass license)
{
  switch (license) {
    case LicenseClass::Technician: return QStringLiteral ("Technician");
    case LicenseClass::General:    return QStringLiteral ("General");
    case LicenseClass::Advanced:   return QStringLiteral ("Advanced");
    case LicenseClass::Extra:      return QStringLiteral ("Amateur Extra");
    case LicenseClass::NotEnforced: break;
  }
  return QStringLiteral ("not enforced");
}

int occupied_bandwidth_hz (QString const& mode)
{
  if (mode.startsWith ("FT8")) return 50;
  if (mode.startsWith ("FT4")) return 90;
  if (mode.startsWith ("JT9")) return 16;
  if (mode.startsWith ("JT65")) return 180;   // JT65A; JTDX uses A on HF
  if (mode.startsWith ("T10")) return 100;
  if (mode.startsWith ("WSPR")) return 6;
  return 200;                                 // unknown: be conservative
}

Result check_privileges (qint64 low_hz, qint64 high_hz, LicenseClass license)
{
  Result r;
  if (license == LicenseClass::NotEnforced) return r;

  if (near_60m (low_hz, high_hz)) {
    if (license < LicenseClass::General) {
      r.allowed = false;
      r.reason = QStringLiteral ("60 m requires a General class or higher license");
    } else if (!in_60m_channel (low_hz, high_hz)) {
      r.allowed = false;
      r.reason = QStringLiteral ("signal %1-%2 is not inside a 60 m channel (97.303(h))")
                 .arg (khz (low_hz), khz (high_hz));
    }
    return r;
  }

  // Advanced has the same data privileges as General below 30 MHz.
  LicenseClass effective = (license == LicenseClass::Advanced) ? LicenseClass::General : license;

  // The signal may straddle two adjacent rows (Extra slice + General slice);
  // require every Hz to be covered by a row this license may use.
  qint64 cursor = low_hz;
  bool progressed = true;
  while (cursor <= high_hz && progressed) {
    progressed = false;
    for (auto const& s : kDataSegments) {
      if (cursor >= s.low && cursor <= s.high && effective >= s.min_class) {
        cursor = s.high + 1;
        progressed = true;
        break;
      }
    }
  }
  if (cursor <= high_hz) {
    r.allowed = false;
    r.reason = QStringLiteral ("%1 does not allow data emissions at %2")
               .arg (license_name (license), khz (cursor));
  }
  return r;
}

AutoControl automatic_control (qint64 low_hz, qint64 high_hz)
{
  if (near_60m (low_hz, high_hz)) return AutoControl::Prohibited;
  if (low_hz >= 50000000LL) return AutoControl::Full;
  for (auto const& s : kAutoSegments) {
    if (low_hz >= s.low && high_hz <= s.high) return AutoControl::Full;
  }
  return AutoControl::RespondingOnly;
}

qint64 auto_control_tune_frequency (qint64 dial_hz, LicenseClass license)
{
  qint64 best = 0;
  qint64 bestDist = 200000LL + 1;
  for (auto const& seg : kAutoSegments) {
    qint64 mid = (seg.low + seg.high) / 2;
    qint64 dist = qAbs (mid - dial_hz);
    if (dist >= bestDist) continue;
    if (!check_transmission (mid, 0, QStringLiteral ("FT8"), true, true, false, license).allowed) continue;
    best = mid;
    bestDist = dist;
  }
  return best;
}

Result check_transmission (qint64 dial_hz, int audio_hz, QString const& mode,
                           bool tune, bool automatic, bool is_cq,
                           LicenseClass license)
{
  qint64 low = dial_hz + qMax (0, audio_hz);
  qint64 high = low + (tune ? 1 : occupied_bandwidth_hz (mode));

  Result r = check_privileges (low, high, license);
  if (!r.allowed) return r;

  if (automatic) {
    if (high - low > 500) {
      r.allowed = false;
      r.reason = QStringLiteral ("bandwidth over 500 Hz is not allowed under automatic control (97.221(c)(2))");
      return r;
    }
    switch (automatic_control (low, high)) {
      case AutoControl::Prohibited:
        r.allowed = false;
        r.reason = QStringLiteral ("automatic control is not allowed on the 60 m channels (97.221(c))");
        return r;
      case AutoControl::RespondingOnly:
        if (is_cq) {
          r.allowed = false;
          r.reason = QStringLiteral ("an unattended station may not call CQ here; it may only answer (97.221(c)(1))");
          return r;
        }
        if (tune) {
          r.allowed = false;
          r.reason = QStringLiteral ("an unattended TUNE carrier is not a response to interrogation (97.221(c)(1))");
          return r;
        }
        break;
      case AutoControl::Full:
        break;
    }
  }
  return r;
}
}

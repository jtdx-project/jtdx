#include "BandPlanner.h"

#include <cmath>
#include <QDate>
#include <QJsonArray>
#include <QJsonDocument>
#include <QJsonObject>
#include <QtGlobal>

namespace BandPlanner
{
namespace
{
  double const kPi = 3.14159265358979323846;
  double deg2rad (double d) { return d * kPi / 180.; }
  double rad2deg (double r) { return r * 180. / kPi; }
  double clamp01 (double x) { return qBound (0., x, 1.); }

  // 0 at or below `lo`, 1 at or above `hi`, linear between.
  double ramp (double x, double lo, double hi)
  {
    if (hi <= lo) return x >= hi ? 1. : 0.;
    return clamp01 ((x - lo) / (hi - lo));
  }
}

bool grid_to_latlon (QString const& grid_in, double& lat, double& lon)
{
  QString g = grid_in.trimmed ().toUpper ();
  if (g.size () < 4) return false;
  QChar a = g[0], b = g[1], c = g[2], d = g[3];
  if (a < 'A' || a > 'R' || b < 'A' || b > 'R' || !c.isDigit () || !d.isDigit ()) return false;
  lon = (a.unicode () - 'A') * 20. - 180. + (c.unicode () - '0') * 2.;
  lat = (b.unicode () - 'A') * 10. - 90. + (d.unicode () - '0') * 1.;
  if (g.size () >= 6) {
    QChar e = g[4], f = g[5];
    if (e >= 'A' && e <= 'X' && f >= 'A' && f <= 'X') {
      lon += (e.unicode () - 'A') * (2. / 24.) + 1. / 24.;
      lat += (f.unicode () - 'A') * (1. / 24.) + 0.5 / 24.;
      return true;
    }
  }
  lon += 1.;   // center of the 4-character square
  lat += 0.5;
  return true;
}

double sun_elevation_deg (double lat, double lon, QDateTime const& utc_in)
{
  QDateTime utc = utc_in.toUTC ();
  int doy = utc.date ().dayOfYear ();
  double hour = utc.time ().hour () + utc.time ().minute () / 60. + utc.time ().second () / 3600.;
  // Approximate solar declination and equation of time (minutes).
  double gamma = 2. * kPi / 365. * (doy - 1 + (hour - 12.) / 24.);
  double decl = 0.006918 - 0.399912 * std::cos (gamma) + 0.070257 * std::sin (gamma)
    - 0.006758 * std::cos (2 * gamma) + 0.000907 * std::sin (2 * gamma)
    - 0.002697 * std::cos (3 * gamma) + 0.00148 * std::sin (3 * gamma);
  double eqtime = 229.18 * (0.000075 + 0.001868 * std::cos (gamma) - 0.032077 * std::sin (gamma)
                            - 0.014615 * std::cos (2 * gamma) - 0.040849 * std::sin (2 * gamma));
  double solar_min = hour * 60. + eqtime + 4. * lon;  // true solar time, minutes
  double ha = deg2rad (solar_min / 4. - 180.);
  double phi = deg2rad (lat);
  double s = std::sin (phi) * std::sin (decl) + std::cos (phi) * std::cos (decl) * std::cos (ha);
  return rad2deg (std::asin (qBound (-1., s, 1.)));
}

double predicted_openness (QString const& band, double elev, int month, double lat,
                           Solar const& solar_in, QString * why)
{
  // Without fresh solar data assume a middling cycle.
  Solar solar = solar_in;
  if (!solar.valid) { solar.sfi = 110.; solar.kp = 2.; }

  double day = ramp (elev, -6., 10.);        // 0 night .. 1 full day
  double night = 1. - ramp (elev, -12., 0.);  // 1 after nautical dusk
  double grey = (elev > -8. && elev < 6.) ? 1. : 0.;
  bool northern = lat >= 0.;
  bool summer = northern ? (month >= 5 && month <= 8) : (month >= 11 || month <= 2);
  bool winter = northern ? (month >= 11 || month <= 2) : (month >= 5 && month <= 8);

  double v = 0.;
  QString r;
  if (band == "160m") {
    v = 0.9 * night + 0.2 * grey;
    if (summer) v *= 0.6;  // static and short nights
    r = night > 0.5 ? "night band, dark now" : "night band, sun up";
  } else if (band == "80m") {
    v = 0.8 * night + 0.25 * grey + 0.1 * day;
    if (summer) v *= 0.75;
    r = night > 0.5 ? "night band, dark now" : "mostly local in daylight";
  } else if (band == "40m") {
    v = 0.9 * night + 0.35 * grey + 0.45 * day;
    r = night > 0.5 ? "good at night" : "regional by day";
  } else if (band == "30m") {
    v = 0.7 * night + 0.35 * grey + 0.6 * day;
    r = "all-day band";
  } else if (band == "20m") {
    double sfi_n = ramp (solar.sfi, 70., 150.);
    v = 0.9 * day + 0.3 * grey + night * (0.15 + 0.45 * sfi_n);
    r = day > 0.5 ? "daytime workhorse" : (sfi_n > 0.5 ? "open late on high flux" : "fading after dark");
  } else if (band == "17m") {
    v = day * (0.35 + 0.6 * ramp (solar.sfi, 80., 140.)) + night * 0.15 * ramp (solar.sfi, 150., 220.);
    r = day > 0.5 ? QString ("daylight, SFI %1").arg (qRound (solar.sfi)) : "needs daylight";
  } else if (band == "15m") {
    v = day * (0.2 + 0.75 * ramp (solar.sfi, 90., 160.)) + night * 0.1 * ramp (solar.sfi, 170., 240.);
    r = day > 0.5 ? QString ("daylight, SFI %1").arg (qRound (solar.sfi)) : "needs daylight";
  } else if (band == "12m") {
    v = day * (0.1 + 0.8 * ramp (solar.sfi, 100., 180.));
    r = day > 0.5 ? QString ("daylight, SFI %1").arg (qRound (solar.sfi)) : "needs daylight";
  } else if (band == "10m") {
    v = day * (0.1 + 0.85 * ramp (solar.sfi, 110., 190.));
    if (summer) v = qMax (v, 0.35 * day);  // sporadic E
    r = day > 0.5 ? QString ("daylight, SFI %1").arg (qRound (solar.sfi)) : "needs daylight";
  } else if (band == "6m") {
    v = day * (0.05 + 0.5 * ramp (solar.sfi, 160., 250.));
    if (summer) v = qMax (v, 0.45 * day);  // sporadic E season
    r = summer ? "sporadic E season" : "needs very high flux";
  } else {
    if (why) *why = "not modeled";
    return 0.;
  }
  if (winter && (band == "160m" || band == "80m" || band == "40m")) v *= 1.1;

  // Geomagnetic storms hurt the higher bands and polar paths first.
  if (solar.kp >= 4.) {
    double hit = ramp (solar.kp, 4., 7.);
    bool high = band == "20m" || band == "17m" || band == "15m" || band == "12m" || band == "10m";
    v *= 1. - (high ? 0.5 : 0.25) * hit;
    r += QString (", Kp %1").arg (solar.kp, 0, 'f', 1);
  }
  if (why) *why = r;
  return clamp01 (v);
}

double observed_activity (Observed const& o, qint64 now_ms)
{
  if (o.cycles < 4 || o.last_ms <= 0) return -1.;
  double age_min = (now_ms - o.last_ms) / 60000.;
  if (age_min > 120.) return -1.;
  // 25+ decodes per FT8 cycle is a busy band.
  return clamp01 (o.avg_decodes / 25.);
}

QList<BandScore> score_bands (QList<QString> const& bands, QString const& grid,
                              QDateTime const& utc, Solar const& solar,
                              QHash<QString, Observed> const& observed)
{
  QList<BandScore> out;
  double lat = 0., lon = 0.;
  bool have_place = grid_to_latlon (grid, lat, lon);
  double elev = have_place ? sun_elevation_deg (lat, lon, utc) : 0.;
  int month = utc.toUTC ().date ().month ();
  qint64 now = utc.toMSecsSinceEpoch ();
  for (auto const& b : bands) {
    BandScore s;
    s.band = b;
    QString why;
    s.predicted = predicted_openness (b, elev, month, lat, solar, &why);
    Observed o = observed.value (b);
    s.observed = observed_activity (o, now);
    if (s.observed >= 0.) {
      // Fresh data wins more weight the newer it is.
      double age_min = (now - o.last_ms) / 60000.;
      double w = age_min < 30. ? 0.7 : 0.4;
      s.score = (1. - w) * s.predicted + w * s.observed;
      s.reason = QString ("%1; heard %2 decodes/cycle %3 min ago")
        .arg (why).arg (o.avg_decodes, 0, 'f', 1).arg (qRound (age_min));
    } else {
      s.score = s.predicted;
      s.reason = why;
    }
    out << s;
  }
  return out;
}

QString decide_hop (QString const& current, QList<BandScore> const& scores,
                    double minutes_here, bool busy, Observed const& here,
                    HopPolicy const& policy, QString * why)
{
  auto say = [why] (QString const& s) { if (why) *why = s; };
  if (busy) { say ("QSO in progress"); return {}; }
  if (scores.isEmpty ()) { say ("no bands selected"); return {}; }

  // A band we measured in the last two hours as no busier than this one is
  // not worth a hop, whatever the time-of-day prediction says. Without this
  // the planner rotated between dead bands all night.
  bool measured_here = here.cycles >= 4;
  auto known_worse = [&] (BandScore const& s) {
    return measured_here && s.band != current && s.observed >= 0.
        && s.observed * 25. <= here.avg_decodes;
  };
  BandScore const* best = nullptr;
  BandScore const* cur = nullptr;
  BandScore const* skipped = nullptr;
  for (auto const& s : scores) {
    if (s.band == current) cur = &s;
    if (known_worse (s)) {
      if (!skipped || s.score > skipped->score) skipped = &s;
      continue;
    }
    if (!best || s.score > best->score) best = &s;
  }
  if (!best || best->band == current) {
    if (skipped && (!cur || skipped->score > cur->score))
      say (QString ("%1 was no busier (%2 decodes/cycle) when last heard")
           .arg (skipped->band).arg (skipped->observed * 25., 0, 'f', 1));
    else
      say ("current band is the best choice");
    return {};
  }

  bool dead = here.cycles >= 4 && here.avg_decodes < policy.dead_decodes;
  if (dead && minutes_here >= policy.dead_band_min) {
    say (QString ("%1 is dead (%2 decodes/cycle); %3 looks better: %4")
         .arg (current).arg (here.avg_decodes, 0, 'f', 1).arg (best->band).arg (best->reason));
    return best->band;
  }
  if (minutes_here < policy.min_dwell_min) {
    say (QString ("staying at least %1 min on %2").arg (policy.min_dwell_min).arg (current));
    return {};
  }
  double cur_score = cur ? cur->score : 0.;
  if (best->score >= cur_score + policy.switch_margin) {
    say (QString ("%1 (%2) beats %3 (%4): %5")
         .arg (best->band).arg (best->score, 0, 'f', 2).arg (current)
         .arg (cur_score, 0, 'f', 2).arg (best->reason));
    return best->band;
  }
  say (QString ("%1 is close enough to the best (%2)").arg (current).arg (best->band));
  return {};
}

bool parse_f107 (QByteArray const& json, double& sfi)
{
  auto doc = QJsonDocument::fromJson (json);
  if (!doc.isArray ()) return false;
  // Newest entry first; pick the most recent by time_tag to be safe.
  QString best_tag;
  bool found = false;
  for (auto const& v : doc.array ()) {
    auto o = v.toObject ();
    double f = o.value ("flux").toDouble (-1.);
    QString tag = o.value ("time_tag").toString ();
    if (f > 0. && f < 1000. && (!found || tag > best_tag)) {
      sfi = f; best_tag = tag; found = true;
    }
  }
  return found;
}

bool parse_kp (QByteArray const& json, double& kp)
{
  auto doc = QJsonDocument::fromJson (json);
  if (!doc.isArray ()) return false;
  QString best_tag;
  bool found = false;
  for (auto const& v : doc.array ()) {
    double k = -1.;
    QString tag;
    if (v.isObject ()) {
      auto o = v.toObject ();
      k = o.value ("Kp").toDouble (-1.);
      tag = o.value ("time_tag").toString ();
    } else if (v.isArray ()) {
      // Older format: [["time_tag","Kp",...], ["2026-12-08 15:00:00","1.67",...]]
      auto a = v.toArray ();
      if (a.size () < 2) continue;
      bool ok = false;
      k = a.at (1).toString ().toDouble (&ok);
      if (!ok) continue;
      tag = a.at (0).toString ();
    }
    if (k >= 0. && k <= 9. && (!found || tag > best_tag)) {
      kp = k; best_tag = tag; found = true;
    }
  }
  return found;
}
}

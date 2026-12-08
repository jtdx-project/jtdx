// Picks the HF/6 m band most likely to be productive right now for FT8/FT4
// style operation, and decides when an automatic band switch is worth it.
//
// Inputs:
//   * Sun elevation at the station (from grid, date and UTC time), which
//     drives day/night/greyline behavior of each band.
//   * Solar flux (10.7 cm SFI) and planetary Kp from NOAA SWPC.
//   * What JTDX actually decoded on each band on recent visits.
//
// Pure logic with no GUI or network dependency so it can be unit tested.
// The prediction is a rule-of-thumb model, not a propagation engine; the
// observed decode rates correct it as the session goes on.

#ifndef BAND_PLANNER_H
#define BAND_PLANNER_H

#include <QByteArray>
#include <QDateTime>
#include <QHash>
#include <QList>
#include <QString>

namespace BandPlanner
{
  struct Solar {
    bool valid = false;
    double sfi = 0.;      // 10.7 cm solar flux units
    double kp = 0.;       // planetary K index, 0..9
    qint64 fetched_ms = 0;
  };

  // What the station heard on one band.
  struct Observed {
    double avg_decodes = 0.;  // moving average of decodes per RX cycle
    int cycles = 0;           // RX cycles observed (lifetime this session)
    int qsos = 0;             // QSOs logged on this band this session
    qint64 last_ms = 0;       // last time a cycle was observed here
  };

  struct BandScore {
    QString band;
    double predicted = 0.;  // 0..1 from sun/solar model
    double observed = -1.;  // 0..1 from recent decodes, -1 if no fresh data
    double score = 0.;      // blended 0..1
    QString reason;
  };

  // Maidenhead grid (4 or 6 characters) to latitude/longitude in degrees.
  // Returns false for an invalid grid.
  bool grid_to_latlon (QString const& grid, double& lat, double& lon);

  // Sun elevation in degrees at the given place and UTC time.
  double sun_elevation_deg (double lat, double lon, QDateTime const& utc);

  // Model-only openness of a band, 0..1. `band` is a JTDX band name
  // such as "20m". Unknown bands return 0.
  double predicted_openness (QString const& band, double sun_elev_deg, int month,
                             double lat, Solar const& solar, QString * why = nullptr);

  // Observed activity, 0..1, or -1 when the data is missing or stale.
  double observed_activity (Observed const& o, qint64 now_ms);

  // Scores every band in `bands`.
  QList<BandScore> score_bands (QList<QString> const& bands, QString const& grid,
                                QDateTime const& utc, Solar const& solar,
                                QHash<QString, Observed> const& observed);

  struct HopPolicy {
    int min_dwell_min = 15;        // stay at least this long on a band
    int dead_band_min = 6;         // ...unless it is dead for this long
    double dead_decodes = 2.;      // "dead" = fewer decodes per cycle than this
    double switch_margin = 0.15;   // best must beat current by this much
  };

  // Returns the band to switch to, or an empty string to stay.
  //   current        - current band
  //   minutes_here   - minutes since arriving on the current band
  //   busy           - a QSO is in progress or TX is active
  QString decide_hop (QString const& current, QList<BandScore> const& scores,
                      double minutes_here, bool busy, Observed const& here,
                      HopPolicy const& policy, QString * why = nullptr);

  // NOAA SWPC JSON parsers. Return false if nothing usable was found.
  //   f107: https://services.swpc.noaa.gov/json/f107_cm_flux.json
  //   kp:   https://services.swpc.noaa.gov/products/noaa-planetary-k-index.json
  bool parse_f107 (QByteArray const& json, double& sfi);
  bool parse_kp (QByteArray const& json, double& kp);
}

#endif

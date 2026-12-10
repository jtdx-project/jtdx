// Unit tests for passive-mode decision logic: FCC transmit checks, goal
// scoring, retry budgets and StationTracker pileup/busy tracking.
//
// Plain executable (no test framework): prints each failure and exits
// non-zero if any check fails.

#include <cstdio>
#include <QString>

#include "FccCompliance.h"
#include "PassiveGoal.h"
#include "StationTracker.h"
#include "PowerMonitor.h"
#include "BandPlanner.h"
#include <QDateTime>
#include <cmath>

namespace
{
  int g_failures = 0;
  int g_checks = 0;

  void check (bool ok, char const * what, int line)
  {
    ++g_checks;
    if (!ok) {
      ++g_failures;
      std::printf ("FAIL line %d: %s\n", line, what);
    }
  }
#define CHECK(expr) check ((expr), #expr, __LINE__)

  using namespace FccCompliance;
  using PassiveGoal::Goal;
  using PassiveGoal::Features;

  bool tx_ok (qint64 dial, int audio, QString const& mode, LicenseClass lc,
              bool automatic = false, bool cq = false, bool tune = false)
  {
    return check_transmission (dial, audio, mode, tune, automatic, cq, lc).allowed;
  }

  void test_privileges ()
  {
    // Standard FT8 dial frequencies, typical 300-2700 Hz offsets.
    CHECK (tx_ok (14074000, 1500, "FT8", LicenseClass::General));
    CHECK (tx_ok (7074000, 2500, "FT8", LicenseClass::General));
    CHECK (tx_ok (3573000, 1000, "FT8", LicenseClass::General));
    CHECK (tx_ok (10136000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (18100000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (21074000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (24915000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (28074000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (1840000, 1200, "FT8", LicenseClass::General));
    CHECK (tx_ok (50313000, 1200, "FT8", LicenseClass::General));

    // Technician: no HF data except 10 m.
    CHECK (!tx_ok (14074000, 1500, "FT8", LicenseClass::Technician));
    CHECK (!tx_ok (7074000, 1500, "FT8", LicenseClass::Technician));
    CHECK (tx_ok (28074000, 1500, "FT8", LicenseClass::Technician));
    CHECK (tx_ok (50313000, 1500, "FT8", LicenseClass::Technician));
    CHECK (tx_ok (144174000, 1500, "FT8", LicenseClass::Technician));

    // Extra-only slices.
    CHECK (!tx_ok (14010000, 1000, "FT8", LicenseClass::General));
    CHECK (tx_ok (14010000, 1000, "FT8", LicenseClass::Extra));
    CHECK (!tx_ok (7010000, 1000, "FT8", LicenseClass::Advanced));
    // Straddling the Extra/General edge is fine for Extra.
    CHECK (tx_ok (14024000, 980, "FT8", LicenseClass::Extra));
    CHECK (!tx_ok (14024000, 980, "FT8", LicenseClass::General));

    // Top band edges: data stops at 14.150 / 7.125 / 3.600 MHz.
    CHECK (!tx_ok (14149000, 990, "FT8", LicenseClass::Extra));
    CHECK (tx_ok (14149000, 900, "FT8", LicenseClass::Extra));
    CHECK (!tx_ok (3599000, 980, "FT8", LicenseClass::Extra));

    // Out of band entirely.
    CHECK (!tx_ok (14400000, 1000, "FT8", LicenseClass::Extra));

    // Not enforced: anything goes on the privilege check.
    CHECK (tx_ok (14400000, 1000, "FT8", LicenseClass::NotEnforced));

    // 60 m: General+, signal inside a channel. 5357 kHz dial + 1500 Hz is
    // the channel center (5358.5 kHz).
    CHECK (tx_ok (5357000, 1500, "FT8", LicenseClass::General));
    CHECK (tx_ok (5357000, 2800, "FT8", LicenseClass::General));
    CHECK (!tx_ok (5357000, 50, "FT8", LicenseClass::General));
    CHECK (!tx_ok (5357000, 1500, "FT8", LicenseClass::Technician));

    // Tune carrier counts too.
    CHECK (!tx_ok (14074000, 1500, "FT8", LicenseClass::Technician, false, false, true));
  }

  void test_automatic_control ()
  {
    CHECK (automatic_control (50313000, 50314000) == AutoControl::Full);
    CHECK (automatic_control (14096000, 14096050) == AutoControl::Full);
    CHECK (automatic_control (14075500, 14075550) == AutoControl::RespondingOnly);
    CHECK (automatic_control (5358500, 5358550) == AutoControl::Prohibited);

    // Answering on 20 m unattended is allowed; calling CQ is not.
    CHECK (tx_ok (14074000, 1500, "FT8", LicenseClass::General, true, false));
    CHECK (!tx_ok (14074000, 1500, "FT8", LicenseClass::General, true, true));
    // On 6 m automatic control is fully allowed, CQ included.
    CHECK (tx_ok (50313000, 1500, "FT8", LicenseClass::General, true, true));
    // 60 m never under automatic control.
    CHECK (!tx_ok (5357000, 1500, "FT8", LicenseClass::General, true, false));
    // Unattended tune on HF is refused.
    CHECK (!tx_ok (14074000, 1500, "FT8", LicenseClass::General, true, false, true));

    // Where an unattended band-change tune can go instead: a 97.221(b) segment.
    CHECK (auto_control_tune_frequency (14074000, LicenseClass::General) == 14097250);
    CHECK (auto_control_tune_frequency (7074000, LicenseClass::General) == 7102500);
    CHECK (auto_control_tune_frequency (3573000, LicenseClass::General) == 3592500);
    CHECK (auto_control_tune_frequency (18100000, LicenseClass::General) == 18107500);
    CHECK (auto_control_tune_frequency (28074000, LicenseClass::General) == 28154500);
    CHECK (auto_control_tune_frequency (5357000, LicenseClass::General) == 0);   // 60 m: none
    CHECK (auto_control_tune_frequency (7074000, LicenseClass::Technician) == 0); // no 40 m data privileges
    CHECK (tx_ok (auto_control_tune_frequency (14074000, LicenseClass::General), 0, "FT8", LicenseClass::General, true, false, true));

    // Reasons are filled in.
    auto r = check_transmission (14074000, 1500, "FT8", false, true, true, LicenseClass::General);
    CHECK (!r.allowed && r.reason.contains ("97.221"));
  }

  Features base_station ()
  {
    Features f;
    f.prio = 1;
    f.age_sec = 10;
    f.snr_avg = -12;
    return f;
  }

  void test_goal_scoring ()
  {
    // NewDxcc: a weak new entity beats a loud worked one.
    Features loud = base_station ();
    loud.snr_avg = 0; loud.active_operator = true;
    Features dx = base_station ();
    dx.snr_avg = -20; dx.new_dxcc = true;
    CHECK (PassiveGoal::score (Goal::NewDxcc, dx) > PassiveGoal::score (Goal::NewDxcc, loud));

    // MaxQsoRate: the loud idle operator beats the weak new entity.
    CHECK (PassiveGoal::score (Goal::MaxQsoRate, loud) > PassiveGoal::score (Goal::MaxQsoRate, dx));

    // MaxQsoRate: a pileup costs more than it does in Balanced.
    Features piled = loud; piled.pileup = 4;
    int rate_drop = PassiveGoal::score (Goal::MaxQsoRate, loud) - PassiveGoal::score (Goal::MaxQsoRate, piled);
    int bal_drop = PassiveGoal::score (Goal::Balanced, loud) - PassiveGoal::score (Goal::Balanced, piled);
    CHECK (rate_drop > bal_drop);

    // Busy is a heavy penalty for every goal.
    for (int g = 0; g < PassiveGoal::kGoalCount; ++g) {
      Features busy = loud; busy.busy = true;
      CHECK (PassiveGoal::score (Goal (g), busy) < PassiveGoal::score (Goal (g), loud));
    }

    // NewRegions: a new CQ zone beats a new call.
    Features zone = base_station (); zone.new_cqz = true;
    Features call = base_station (); call.new_call = true;
    CHECK (PassiveGoal::score (Goal::NewRegions, zone) > PassiveGoal::score (Goal::NewRegions, call));
    // NewCalls: the reverse.
    CHECK (PassiveGoal::score (Goal::NewCalls, call) > PassiveGoal::score (Goal::NewCalls, zone));

    // LongDistance: farther wins.
    Features near = base_station (); near.distance_km = 1500;
    Features far = base_station (); far.distance_km = 14000;
    CHECK (PassiveGoal::score (Goal::LongDistance, far) > PassiveGoal::score (Goal::LongDistance, near));

    // Region penalty never hides a needed DXCC in NewDxcc.
    Features dx_unheard = dx; dx_unheard.region_hears_us = -1;
    CHECK (PassiveGoal::score (Goal::NewDxcc, dx_unheard) == PassiveGoal::score (Goal::NewDxcc, dx));

    // Balanced keeps the old rule: region penalty only for plain stations.
    Features wanted = base_station (); wanted.prio = 20; wanted.region_hears_us = -1;
    Features wanted_heard = wanted; wanted_heard.region_hears_us = 0;
    CHECK (PassiveGoal::score (Goal::Balanced, wanted) == PassiveGoal::score (Goal::Balanced, wanted_heard));

    // Pinned always wins.
    Features pinned = base_station (); pinned.pinned = true; pinned.busy = true;
    CHECK (PassiveGoal::score (Goal::MaxQsoRate, pinned) == 10000);

    // Repeated unanswered calls lower the score (fatigue).
    Features tired = loud; tired.unanswered_calls = 3;
    CHECK (PassiveGoal::score (Goal::Balanced, tired) < PassiveGoal::score (Goal::Balanced, loud));
  }

  void test_retry_budget ()
  {
    Features plain = base_station ();
    Features dx = base_station (); dx.new_dxcc = true;
    CHECK (PassiveGoal::retry_budget (Goal::Balanced, plain, 5) == 5);
    CHECK (PassiveGoal::retry_budget (Goal::MaxQsoRate, plain, 5) == 4);
    CHECK (PassiveGoal::retry_budget (Goal::MaxQsoRate, plain, 1) == 2);
    CHECK (PassiveGoal::retry_budget (Goal::NewDxcc, dx, 5) == 9);
    CHECK (PassiveGoal::retry_budget (Goal::NewDxcc, plain, 5) == 4);
    CHECK (PassiveGoal::retry_budget (Goal::NewDxcc, dx, 20) == 12);   // capped
  }

  void test_goal_keys ()
  {
    for (int g = 0; g < PassiveGoal::kGoalCount; ++g) {
      CHECK (PassiveGoal::goal_from_key (PassiveGoal::goal_key (Goal (g))) == Goal (g));
    }
    CHECK (PassiveGoal::goal_from_key ("nonsense") == Goal::Balanced);
  }

  void test_station_tracker ()
  {
    StationTracker t;
    qint64 now = 1000000;
    // DX CQs, then three stations call it, then it answers one of them.
    t.note_decode ("JA1ABC", "", "KO4KUW", true, -10, "PM95", now);
    t.note_decode ("W1AAA", "JA1ABC", "KO4KUW", false, -5, "FN42", now + 1000);
    t.note_decode ("W2BBB", "JA1ABC", "KO4KUW", false, -5, "FN31", now + 2000);
    t.note_decode ("W3CCC", "JA1ABC", "KO4KUW", false, -5, "FM19", now + 3000);
    CHECK (t.pileup ("JA1ABC", now + 4000) == 3);
    t.note_decode ("JA1ABC", "W1AAA", "KO4KUW", false, -10, "", now + 15000);
    // W1AAA is now the partner and no longer counts as queued.
    CHECK (t.pileup ("JA1ABC", now + 16000) == 2);
    CHECK (t.is_busy_now ("JA1ABC", now + 16000));
    // Old callers age out of the window.
    CHECK (t.pileup ("JA1ABC", now + 120000) == 0);
    // A fresh CQ clears busy.
    t.note_decode ("JA1ABC", "", "KO4KUW", true, -10, "PM95", now + 60000);
    CHECK (!t.is_busy_now ("JA1ABC", now + 61000));

    // Replies to us are counted.
    t.note_decode ("JA1ABC", "KO4KUW", "KO4KUW", false, -10, "", now + 75000);
    CHECK (t.get ("JA1ABC").times_replied_to_us == 1);

    // Prune drops old entries.
    t.prune (now + 3 * 3600 * 1000, 120);
    CHECK (!t.has ("JA1ABC"));
  }
}

static void test_power_monitor ()
{
  using V = PowerMonitor::Verdict;
  PowerMonitor m;
  // Rig that never reports power: never trips.
  CHECK (m.end_tx ("20m", 0) == V::NoData);
  CHECK (m.end_tx ("20m", 0) == V::NoData);
  // KX2 at 10 W on 20 m: first reading sets the baseline.
  CHECK (m.end_tx ("20m", 10000) == V::NoData);
  CHECK (m.end_tx ("20m", 9800) == V::Ok);
  // Small drop (battery sag) is fine and follows the baseline.
  CHECK (m.end_tx ("20m", 8000) == V::Ok);
  CHECK (m.baseline_mw ("20m") < 10000 && m.baseline_mw ("20m") > 8000);
  // SWR fold-back to ~2 W: three low TXs in a row trip.
  CHECK (m.end_tx ("20m", 2000) == V::Low);
  CHECK (m.end_tx ("20m", 1500) == V::Low);
  CHECK (m.end_tx ("20m", 0) == V::Tripped);
  // A good TX clears the streak.
  m.clear_streak ();
  CHECK (m.end_tx ("20m", 9500) == V::Ok);
  CHECK (m.streak () == 0);
  // One low TX between good ones never trips.
  CHECK (m.end_tx ("20m", 1000) == V::Low);
  CHECK (m.end_tx ("20m", 9000) == V::Ok);
  CHECK (m.streak () == 0);
  // Baselines are per band (KX2 PC max differs by band).
  CHECK (m.end_tx ("40m", 12000) == V::NoData);
  CHECK (m.end_tx ("40m", 11000) == V::Ok);
  m.reset ();
  CHECK (m.baseline_mw ("20m") == 0.);
}

static void test_band_planner ()
{
  using namespace BandPlanner;
  double lat = 0, lon = 0;
  CHECK (grid_to_latlon ("FM14bg", lat, lon));
  CHECK (lat > 34. && lat < 35. && lon > -78. && lon < -77.);
  CHECK (grid_to_latlon ("JO65", lat, lon));
  CHECK (std::fabs (lat - 55.5) < 0.01 && std::fabs (lon - 13.) < 0.01);
  CHECK (!grid_to_latlon ("ZZ99", lat, lon));
  CHECK (!grid_to_latlon ("FM", lat, lon));

  // FM14 (North Carolina coast): noon local ~17:00 UTC, midnight ~05:00 UTC.
  grid_to_latlon ("FM14", lat, lon);
  QDateTime noon (QDate (2026, 12, 8), QTime (17, 0), Qt::UTC);
  QDateTime night (QDate (2026, 12, 8), QTime (5, 0), Qt::UTC);
  QDateTime summer_noon (QDate (2026, 6, 21), QTime (17, 0), Qt::UTC);
  CHECK (sun_elevation_deg (lat, lon, noon) > 25. && sun_elevation_deg (lat, lon, noon) < 40.);
  CHECK (sun_elevation_deg (lat, lon, summer_noon) > 70.);
  CHECK (sun_elevation_deg (lat, lon, night) < -40.);

  Solar quiet; quiet.valid = true; quiet.sfi = 120; quiet.kp = 1.7;
  QList<QString> bands {"80m", "40m", "30m", "20m", "17m", "15m", "10m"};
  QHash<QString, Observed> none;
  auto best_of = [] (QList<BandScore> const& l) {
    BandScore b; for (auto const& s : l) if (s.score > b.score) b = s; return b.band; };
  auto at_noon = score_bands (bands, "FM14bg", noon, quiet, none);
  auto at_night = score_bands (bands, "FM14bg", night, quiet, none);
  QString bn = best_of (at_noon), bm = best_of (at_night);
  CHECK (bn == "20m" || bn == "17m" || bn == "15m");
  CHECK (bm == "80m" || bm == "40m");

  // Higher bands need flux.
  Solar low = quiet; low.sfi = 70;
  Solar high = quiet; high.sfi = 200;
  int month = 12;
  double e = sun_elevation_deg (lat, lon, noon);
  CHECK (predicted_openness ("10m", e, month, lat, high) > predicted_openness ("10m", e, month, lat, low) + 0.3);
  // A storm hurts 15 m more than 40 m.
  Solar storm = quiet; storm.kp = 7;
  double d15 = predicted_openness ("15m", e, month, lat, quiet) - predicted_openness ("15m", e, month, lat, storm);
  double d40 = predicted_openness ("40m", e, month, lat, quiet) - predicted_openness ("40m", e, month, lat, storm);
  CHECK (d15 > d40);
  CHECK (predicted_openness ("2m", e, month, lat, quiet) == 0.);

  // Observed decodes override the model: a busy 40 m at noon beats a dead 20 m.
  QHash<QString, Observed> obs;
  qint64 now = noon.toMSecsSinceEpoch ();
  Observed o20; o20.avg_decodes = 0.5; o20.cycles = 20; o20.last_ms = now - 60000;
  Observed o40; o40.avg_decodes = 30; o40.cycles = 20; o40.last_ms = now - 5 * 60000;
  obs.insert ("20m", o20); obs.insert ("40m", o40);
  auto mixed = score_bands (bands, "FM14bg", noon, quiet, obs);
  double s20 = 0, s40 = 0;
  for (auto const& s : mixed) { if (s.band == "20m") s20 = s.score; if (s.band == "40m") s40 = s.score; }
  CHECK (s40 > s20);
  // Stale observations are ignored.
  Observed stale = o40; stale.last_ms = now - 3 * 3600 * 1000;
  CHECK (observed_activity (stale, now) < 0.);
  Observed few = o40; few.cycles = 2;
  CHECK (observed_activity (few, now) < 0.);

  // Hop decisions.
  HopPolicy pol;
  QList<BandScore> sc;
  BandScore a; a.band = "20m"; a.score = 0.4; sc << a;
  BandScore b; b.band = "40m"; b.score = 0.8; sc << b;
  Observed busy_here; busy_here.cycles = 20; busy_here.avg_decodes = 12;
  Observed dead_here; dead_here.cycles = 20; dead_here.avg_decodes = 0.5;
  QString why;
  CHECK (decide_hop ("20m", sc, 30, true, busy_here, pol, &why).isEmpty ());      // QSO in progress
  CHECK (decide_hop ("20m", sc, 5, false, busy_here, pol, &why).isEmpty ());      // min dwell
  CHECK (decide_hop ("20m", sc, 7, false, dead_here, pol, &why) == "40m");        // dead band leaves early
  CHECK (decide_hop ("20m", sc, 3, false, dead_here, pol, &why).isEmpty ());      // ...but not instantly
  CHECK (decide_hop ("20m", sc, 20, false, busy_here, pol, &why) == "40m");       // clearly better
  CHECK (decide_hop ("40m", sc, 20, false, busy_here, pol, &why).isEmpty ());     // already best
  sc[1].score = 0.5;
  CHECK (decide_hop ("20m", sc, 20, false, busy_here, pol, &why).isEmpty ());     // within margin
  CHECK (decide_hop ("20m", {}, 20, false, busy_here, pol, &why).isEmpty ());

  // A band measured recently as no busier than this one is not a target
  // (night of 2026-12-09: 40 m at 1.8/cycle left for 80 m last seen at 0.7).
  QList<BandScore> nsc;
  BandScore n40; n40.band = "40m"; n40.score = 0.36; n40.observed = 1.8 / 25.; nsc << n40;
  BandScore n80; n80.band = "80m"; n80.score = 0.88; n80.observed = 0.7 / 25.; nsc << n80;
  Observed weak40; weak40.cycles = 20; weak40.avg_decodes = 1.8;
  CHECK (decide_hop ("40m", nsc, 30, false, weak40, pol, &why).isEmpty ());     // 80 m was worse
  CHECK (why.contains ("80m"));
  nsc[1].observed = 6. / 25.;
  CHECK (decide_hop ("40m", nsc, 30, false, weak40, pol, &why) == "80m");       // 80 m was busier
  nsc[1].observed = -1.;
  CHECK (decide_hop ("40m", nsc, 30, false, weak40, pol, &why) == "80m");       // 80 m unmeasured

  // NOAA parsers (formats as served in December 2026, plus the older Kp array form).
  double sfi = 0, kp = -1;
  CHECK (parse_f107 (R"([{"time_tag":"2026-12-08T17:00:00","frequency":2800,"flux":121.0},
                         {"time_tag":"2026-12-07T22:00:00","frequency":2800,"flux":125.0}])", sfi));
  CHECK (std::fabs (sfi - 121.) < 0.01);
  CHECK (parse_kp (R"([{"time_tag":"2026-12-08T12:00:00","Kp":1.67},{"time_tag":"2026-12-08T15:00:00","Kp":2.33}])", kp));
  CHECK (std::fabs (kp - 2.33) < 0.01);
  CHECK (parse_kp (R"([["time_tag","Kp","a_running","station_count"],["2026-12-08 12:00:00.000","3.00","15","8"]])", kp));
  CHECK (std::fabs (kp - 3.) < 0.01);
  CHECK (!parse_f107 ("not json", sfi));
  CHECK (!parse_kp ("[]", kp));
}

int main ()
{
  test_privileges ();
  test_automatic_control ();
  test_goal_scoring ();
  test_retry_budget ();
  test_goal_keys ();
  test_station_tracker ();
  test_power_monitor ();
  test_band_planner ();
  std::printf ("%d checks, %d failures\n", g_checks, g_failures);
  return g_failures == 0 ? 0 : 1;
}

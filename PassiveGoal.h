// Goal-driven scoring for passive (answer-only) operation.
//
// MainWindow gathers a Features record for every station that is calling
// CQ, then ranks them with score(). The goal changes which stations are worth
// the airtime and how many calls to spend on each before moving on.
//
// Pure logic, no GUI, so it is unit tested in tests/test_passive_logic.cpp.

#ifndef PASSIVE_GOAL_H
#define PASSIVE_GOAL_H

#include <QString>
#include <QStringList>

namespace PassiveGoal
{
  enum class Goal {
    Balanced = 0,   // previous behavior: JTDX priority plus behavior signals
    MaxQsoRate,     // most completed QSOs per hour
    NewDxcc,        // new DXCC entities (any band first, then this band)
    NewRegions,     // new CQ/ITU zones, grids
    NewCalls,       // callsigns never worked before
    LongDistance    // longest great-circle distance
  };

  int const kGoalCount = 6;

  struct Features {
    // JTDX highlight priority (0..31); depends on the user's highlight settings.
    int prio = 0;

    // Novelty, from the logbook. "_band" means new on this band+mode only.
    bool new_dxcc = false;
    bool new_dxcc_band = false;
    bool new_cqz = false;
    bool new_ituz = false;
    bool new_grid = false;
    bool new_grid_band = false;
    bool new_call = false;          // never worked on any band

    // Behavior, from StationTracker.
    int age_sec = -1;               // since last decode; -1 unknown
    int snr_avg = -99;              // dB; -99 unknown
    bool active_operator = false;   // seen completing QSOs
    bool replied_to_us = false;     // answered us before this session
    bool busy = false;              // mid-QSO with someone else
    int pileup = 0;                 // other stations calling them right now
    int unanswered_calls = 0;       // our calls to them with no reply
    int distance_km = 0;            // 0 unknown

    // Propagation, from the PSK Reporter self-monitor.
    // +1 their continent hears us, -1 it does not, 0 unknown.
    int region_hears_us = 0;

    bool pinned = false;            // user double-clicked: always first
  };

  // Higher is better. Pinned stations always score 10000.
  int score (Goal goal, Features const& f);

  // True when the station is the kind of target this goal exists for.
  // Used for patience (more retries) and to keep region filters from
  // dropping a station the user explicitly wants.
  bool is_goal_target (Goal goal, Features const& f);

  // How many times to call before giving up, given the configured base.
  int retry_budget (Goal goal, Features const& f, int base_retries);

  QString goal_name (Goal goal);
  QString goal_key (Goal goal);          // stable settings key
  Goal goal_from_key (QString const& key);

  // Short "why" text for the candidate panel tooltip.
  QStringList explain (Goal goal, Features const& f);
}

#endif

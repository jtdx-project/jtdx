#include "PassiveGoal.h"

#include <QtGlobal>

namespace PassiveGoal
{
namespace
{
  // Signals that matter for every goal: is the station there, can it hear
  // us, and is it free to answer. Scaled per goal by the caller.
  struct Behavior { int recency, signal, operator_bonus, busy, pileup, fatigue, region; };

  Behavior behavior_terms (Features const& f)
  {
    Behavior b {};
    if (f.age_sec >= 0) {
      if (f.age_sec < 30) b.recency = 20;
      else if (f.age_sec < 5 * 60) b.recency = 10;
      else if (f.age_sec < 15 * 60) b.recency = 3;
    }
    if (f.snr_avg > -90) {
      if (f.snr_avg >= -10) b.signal = 8;
      else if (f.snr_avg >= -18) b.signal = 3;
      else if (f.snr_avg <= -22) b.signal = -5;
    }
    b.operator_bonus = (f.active_operator ? 8 : 0) + (f.replied_to_us ? 12 : 0);
    b.busy = f.busy ? -40 : 0;
    b.pileup = -qMin (15, 3 * qMax (0, f.pileup));
    b.fatigue = -qMin (20, 4 * qMax (0, f.unanswered_calls));
    b.region = f.region_hears_us > 0 ? 12 : (f.region_hears_us < 0 ? -25 : 0);
    return b;
  }

  int distance_points (int km, int per_km, int cap)
  {
    if (km <= 0 || per_km <= 0) return 0;
    return qMin (cap, km / per_km);
  }
}

QString goal_name (Goal goal)
{
  switch (goal) {
    case Goal::Balanced:     return QStringLiteral ("Balanced");
    case Goal::MaxQsoRate:   return QStringLiteral ("Max QSO rate");
    case Goal::NewDxcc:      return QStringLiteral ("New DXCC");
    case Goal::NewRegions:   return QStringLiteral ("New regions (zones/grids)");
    case Goal::NewCalls:     return QStringLiteral ("New callsigns");
    case Goal::LongDistance: return QStringLiteral ("Long-distance DX");
  }
  return QStringLiteral ("Balanced");
}

QString goal_key (Goal goal)
{
  switch (goal) {
    case Goal::Balanced:     return QStringLiteral ("balanced");
    case Goal::MaxQsoRate:   return QStringLiteral ("rate");
    case Goal::NewDxcc:      return QStringLiteral ("dxcc");
    case Goal::NewRegions:   return QStringLiteral ("regions");
    case Goal::NewCalls:     return QStringLiteral ("calls");
    case Goal::LongDistance: return QStringLiteral ("distance");
  }
  return QStringLiteral ("balanced");
}

Goal goal_from_key (QString const& key)
{
  for (int i = 0; i < kGoalCount; ++i) {
    if (goal_key (Goal (i)) == key) return Goal (i);
  }
  return Goal::Balanced;
}

bool is_goal_target (Goal goal, Features const& f)
{
  switch (goal) {
    case Goal::Balanced:     return f.prio >= 5 || f.new_dxcc || f.new_dxcc_band;
    case Goal::MaxQsoRate:   return false;
    case Goal::NewDxcc:      return f.new_dxcc || f.new_dxcc_band;
    case Goal::NewRegions:   return f.new_cqz || f.new_ituz || f.new_grid || f.new_dxcc;
    case Goal::NewCalls:     return f.new_call;
    case Goal::LongDistance: return f.distance_km >= 8000;
  }
  return false;
}

int score (Goal goal, Features const& f)
{
  if (f.pinned) return 10000;

  Behavior b = behavior_terms (f);
  int s = 0;

  switch (goal) {
    case Goal::Balanced:
      // Same shape as the original scorer: JTDX priority + behavior.
      s = f.prio + b.recency + b.signal + b.operator_bonus + b.busy + b.fatigue + b.pileup;
      // Only demote unheard regions for plain stations, as before.
      s += (b.region < 0 && f.prio > 4) ? 0 : b.region;
      break;

    case Goal::MaxQsoRate:
      // Novelty barely matters; the fastest QSO is a loud, idle, recently
      // heard operator with no pileup who already knows we exist.
      s = 2 * b.recency + 2 * b.signal + b.operator_bonus + b.busy
          + 2 * b.pileup + b.fatigue + b.region;
      if (f.new_dxcc || f.new_dxcc_band) s += 3;   // tie-break only
      break;

    case Goal::NewDxcc:
      s = (f.new_dxcc ? 120 : 0) + (f.new_dxcc_band ? 60 : 0)
          + ((f.new_cqz || f.new_ituz) ? 10 : 0) + (f.new_call ? 3 : 0)
          + b.recency + b.signal + b.operator_bonus + b.busy + b.pileup / 2 + b.fatigue;
      // Never let propagation guesses hide a needed entity.
      if (!(f.new_dxcc || f.new_dxcc_band)) s += b.region;
      break;

    case Goal::NewRegions:
      s = (f.new_cqz ? 90 : 0) + (f.new_ituz ? 70 : 0) + (f.new_dxcc ? 60 : 0)
          + (f.new_grid ? 50 : 0) + (f.new_grid_band ? 20 : 0)
          + distance_points (f.distance_km, 500, 20)
          + b.recency + b.signal + b.operator_bonus + b.busy + b.pileup / 2 + b.fatigue;
      if (!is_goal_target (goal, f)) s += b.region;
      break;

    case Goal::NewCalls:
      s = (f.new_call ? 60 : 0) + (f.new_dxcc ? 20 : 0) + (f.new_dxcc_band ? 10 : 0)
          + b.recency + b.signal + b.operator_bonus + b.busy + b.pileup + b.fatigue + b.region;
      break;

    case Goal::LongDistance:
      s = distance_points (f.distance_km, 200, 90) + (f.new_dxcc ? 20 : 0)
          + b.recency + b.signal / 2 + b.operator_bonus + b.busy + b.pileup / 2 + b.fatigue;
      if (f.distance_km < 8000) s += b.region;
      break;
  }
  return s;
}

int retry_budget (Goal goal, Features const& f, int base_retries)
{
  int base = qMax (1, base_retries);
  if (goal == Goal::MaxQsoRate) {
    // Cut losses fast; a station that has not answered in two tries rarely
    // answers on the fourth, and there is usually someone else CQing.
    return qMax (2, base - 1);
  }
  if (is_goal_target (goal, f)) {
    // Worth waiting for, but stop short of camping on a frequency forever.
    return qMin (base + 4, 12);
  }
  if (goal == Goal::Balanced) return base;
  // Not what we're hunting: work it if it's quick, otherwise move on.
  return qMax (2, base - 1);
}

QStringList explain (Goal goal, Features const& f)
{
  QStringList why;
  if (f.pinned) { why << QStringLiteral ("pinned by you"); return why; }
  if (f.new_dxcc) why << QStringLiteral ("new DXCC");
  else if (f.new_dxcc_band) why << QStringLiteral ("new DXCC on band");
  if (f.new_cqz) why << QStringLiteral ("new CQ zone");
  if (f.new_ituz) why << QStringLiteral ("new ITU zone");
  if (f.new_grid) why << QStringLiteral ("new grid");
  else if (f.new_grid_band) why << QStringLiteral ("new grid on band");
  if (f.new_call) why << QStringLiteral ("new call");
  if (f.distance_km > 0) why << QStringLiteral ("%1 km").arg (f.distance_km);
  if (f.snr_avg > -90) why << QStringLiteral ("avg %1 dB").arg (f.snr_avg);
  if (f.busy) why << QStringLiteral ("busy");
  if (f.pileup > 0) why << QStringLiteral ("pileup %1").arg (f.pileup);
  if (f.unanswered_calls > 0) why << QStringLiteral ("%1 unanswered").arg (f.unanswered_calls);
  if (f.region_hears_us > 0) why << QStringLiteral ("region hears us");
  else if (f.region_hears_us < 0) why << QStringLiteral ("region not hearing us");
  if (is_goal_target (goal, f)) why << QStringLiteral ("goal target");
  return why;
}
}

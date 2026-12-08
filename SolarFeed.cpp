#include "SolarFeed.h"

#include <QDateTime>
#include <QNetworkAccessManager>
#include <QNetworkReply>
#include <QNetworkRequest>
#include <QTimer>
#include <QUrl>

namespace
{
  char const * const F107Url = "https://services.swpc.noaa.gov/json/f107_cm_flux.json";
  char const * const KpUrl = "https://services.swpc.noaa.gov/products/noaa-planetary-k-index.json";
  int const RefreshMs = 3 * 3600 * 1000;  // Kp is published every 3 hours
}

SolarFeed::SolarFeed (QNetworkAccessManager * nam, QObject * parent)
  : QObject {parent}
  , nam_ {nam}
  , timer_ {new QTimer {this}}
{
  timer_->setInterval (RefreshMs);
  connect (timer_, &QTimer::timeout, this, &SolarFeed::fetch);
}

void SolarFeed::set_enabled (bool on)
{
  if (on == timer_->isActive ()) return;
  if (on) {
    timer_->start ();
    fetch ();
  } else {
    timer_->stop ();
  }
}

void SolarFeed::fetch ()
{
  if (!nam_) return;
  auto get = [this] (char const * url, void (SolarFeed::*handler) (QNetworkReply *)) {
    QNetworkRequest req {QUrl {url}};
    req.setHeader (QNetworkRequest::UserAgentHeader, "JTDX band planner");
    req.setAttribute (QNetworkRequest::FollowRedirectsAttribute, true);
    auto * reply = nam_->get (req);
    connect (reply, &QNetworkReply::finished, this, [this, reply, handler] {
      (this->*handler) (reply);
      reply->deleteLater ();
    });
  };
  get (F107Url, &SolarFeed::got_f107);
  get (KpUrl, &SolarFeed::got_kp);
}

void SolarFeed::got_f107 (QNetworkReply * reply)
{
  double sfi = 0.;
  if (reply->error () == QNetworkReply::NoError && BandPlanner::parse_f107 (reply->readAll (), sfi)) {
    solar_.sfi = sfi;
    have_sfi_ = true;
    solar_.valid = have_sfi_ && have_kp_;
    solar_.fetched_ms = QDateTime::currentMSecsSinceEpoch ();
    Q_EMIT updated (solar_);
  }
}

void SolarFeed::got_kp (QNetworkReply * reply)
{
  double kp = 0.;
  if (reply->error () == QNetworkReply::NoError && BandPlanner::parse_kp (reply->readAll (), kp)) {
    solar_.kp = kp;
    have_kp_ = true;
    solar_.valid = have_sfi_ && have_kp_;
    solar_.fetched_ms = QDateTime::currentMSecsSinceEpoch ();
    Q_EMIT updated (solar_);
  }
}

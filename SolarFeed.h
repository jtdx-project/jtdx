// Fetches solar flux (SFI) and planetary Kp from NOAA SWPC every few hours
// for the automatic band switcher. No personal data is sent.

#ifndef SOLAR_FEED_H
#define SOLAR_FEED_H

#include <QObject>
#include "BandPlanner.h"

class QNetworkAccessManager;
class QNetworkReply;
class QTimer;

class SolarFeed : public QObject
{
  Q_OBJECT
public:
  explicit SolarFeed (QNetworkAccessManager * nam, QObject * parent = nullptr);

  void set_enabled (bool on);
  BandPlanner::Solar const& solar () const { return solar_; }

Q_SIGNALS:
  void updated (BandPlanner::Solar const&);

private:
  void fetch ();
  void got_f107 (QNetworkReply *);
  void got_kp (QNetworkReply *);

  QNetworkAccessManager * nam_;
  QTimer * timer_;
  BandPlanner::Solar solar_;
  bool have_sfi_ = false;
  bool have_kp_ = false;
};

#endif

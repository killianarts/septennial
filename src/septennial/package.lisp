;;;; package.lisp --- The SEPTENNIAL facade package.
;;;;
;;;; The Bet Din Bet El septennial Torah cycle, in four packages:
;;;;
;;;;   septennial/readings   the 175 sedarim and the author's dated chart
;;;;   septennial/festivals  festival readings, on Shabbat and on weekdays
;;;;   septennial/chart      the chart laid onto any septennial cycle
;;;;   septennial/shabbat    candles, readings and havdalah, joined
;;;;
;;;; This package re-exports all of them, the same way CALENDAR does its
;;;; sub-packages; see src/calendar/package.lisp for why every symbol is
;;;; listed twice.  It must be loaded last.

(uiop:define-package #:septennial
  (:use #:cl)
  (:import-from #:septennial/readings
                #:*shemittah-seder-table*
                #:shemittah-reading
                #:shemittah-readings
                #:shemittah-seder
                #:shemittah-shabbat
                #:torah-reading
                #:torah-reading-cycle
                #:torah-reading-date
                #:torah-reading-john
                #:torah-reading-kind
                #:torah-reading-luke
                #:torah-reading-matthew
                #:torah-reading-occasion
                #:torah-reading-p
                #:torah-reading-peshat
                #:torah-reading-prophets
                #:torah-reading-psalms
                #:torah-reading-remes
                #:torah-reading-seder
                #:torah-reading-title
                #:torah-reading-torah
                #:torah-reading-verses)
  (:import-from #:septennial/festivals
                #:*festival-lectionary*
                #:*festival-lectionary-occasions*
                #:*festival-shabbat-readings*
                #:*weekday-festival-occasions*
                #:festival-lectionary
                #:festival-maftir
                #:festival-prophets
                #:festival-psalms
                #:festival-reading
                #:festival-shabbat
                #:festival-shabbat-readings
                #:occasion-haftarah
                #:occasions-on
                #:weekday-festival
                #:weekday-festival-lectionary
                #:weekday-festival-reading)
  (:import-from #:septennial/chart
                #:*reference-cycle*
                #:chart
                #:chart-next-start
                #:chart-opening
                #:chart-p
                #:chart-round
                #:chart-round-number
                #:chart-round-p
                #:chart-round-slots
                #:chart-rounds
                #:chart-seder-date
                #:chart-slot
                #:chart-slot-absolute
                #:chart-slot-festival
                #:chart-slot-hebrew-date
                #:chart-slot-occasions
                #:chart-slot-p
                #:chart-slot-sedarim
                #:chart-start-year
                #:cycle-start-year
                #:round-end
                #:round-position
                #:round-start
                #:shemittah-chart)
  (:import-from #:septennial/shabbat
                #:*default-location*
                #:format-observance
                #:format-shabbat
                #:observance
                #:observance-day-absolute
                #:observance-day-candles
                #:observance-day-candles-after-nightfall-p
                #:observance-day-gregorian-date
                #:observance-day-hebrew-date
                #:observance-day-name
                #:observance-day-p
                #:observance-day-reading
                #:observance-day-shabbat-p
                #:observance-day-yom-tov
                #:observance-days
                #:observance-end
                #:observance-havdalah
                #:observance-havdalah-date
                #:observance-location
                #:observance-p
                #:observance-start
                #:shabbat
                #:shabbat-absolute
                #:shabbat-candles
                #:shabbat-candles-after-nightfall-p
                #:shabbat-erev-date
                #:shabbat-gregorian-date
                #:shabbat-havdalah
                #:shabbat-havdalah-date
                #:shabbat-hebrew-date
                #:shabbat-location
                #:shabbat-occasion
                #:shabbat-p
                #:shabbat-reading
                #:shabbat-readings
                #:shabbat-yom-tov)
  (:reexport
   #:septennial/readings
   #:septennial/festivals
   #:septennial/chart
   #:septennial/shabbat))

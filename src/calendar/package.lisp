;;;; package.lisp --- The CALENDAR facade package.
;;;;
;;;; Each calendar lives in its own package, so you can depend on exactly
;;;; the ones you need:
;;;;
;;;;   calendar/utils        absolute dates, weekday arithmetic
;;;;   calendar/gregorian    the current civil calendar
;;;;   calendar/iso          ISO commercial weeks
;;;;   calendar/julian       the old civil calendar
;;;;   calendar/islamic      the arithmetic Islamic calendar
;;;;   calendar/hebrew       the Hebrew calendar
;;;;   calendar/mayan        long count, haab, tzolkin
;;;;   calendar/french       the French Revolutionary calendar
;;;;   calendar/old-hindu    the Old Hindu solar and lunisolar calendars
;;;;   calendar/holidays     holidays, as absolute dates
;;;;   calendar/solar        sunrise, sunset, candle lighting
;;;;   calendar/rest-days    festivals, rest days, candles and havdalah
;;;;
;;;; The shemittah Torah cycle is a system of its own, SEPTENNIAL, with its
;;;; own facade; see src/septennial/package.lisp.
;;;;
;;;; This package re-exports all of them, so CALENDAR alone is enough for
;;;; callers that want the whole system.  It must be loaded last: :REEXPORT
;;;; reads the other packages' export lists at load time.
;;;;
;;;; Every symbol is listed twice over: :IMPORT-FROM brings the symbol itself
;;;; in, and :REEXPORT makes it external.  Both are needed.  :REEXPORT alone
;;;; would not do -- it marks a *name* as exported, and interns a fresh,
;;;; unbound symbol when the package does not already hold one, so
;;;; CALENDAR:SUNSET would stop being CALENDAR/SOLAR:SUNSET.  :USE-REEXPORT
;;;; supplies the symbol by using the package, which this system does not do.
;;;;
;;;; That makes the import lists load-bearing rather than decorative: a new
;;;; export in a sub-package that is not added here gets silently reinterned,
;;;; unbound, instead of failing to compile.  FACADE-REEXPORTS-EVERY-SYMBOL in
;;;; tests/package.lisp pins the invariant, so the drift shows up as a test
;;;; failure.

(uiop:define-package #:calendar
  (:use #:cl)
  (:import-from #:calendar/utils
                #:adjusted-mod
                #:extract-day
                #:extract-month
                #:extract-year
                #:kday-on-or-before
                #:quotient
                #:sum)
  (:import-from #:calendar/gregorian
                #:absolute-from-gregorian
                #:gregorian-from-absolute
                #:gregorian-leap-year
                #:gregorian-year-from-absolute
                #:last-day-of-gregorian-month
                #:nth-kday)
  (:import-from #:calendar/iso
                #:absolute-from-iso
                #:iso-from-absolute)
  (:import-from #:calendar/julian
                #:absolute-from-julian
                #:julian-epoch
                #:julian-from-absolute
                #:julian-leap-year
                #:julian-year-from-absolute
                #:last-day-of-julian-month)
  (:import-from #:calendar/islamic
                #:absolute-from-islamic
                #:islamic-epoch
                #:islamic-from-absolute
                #:islamic-leap-year
                #:last-day-of-islamic-month)
  (:import-from #:calendar/hebrew
                #:absolute-from-hebrew
                #:days-in-hebrew-year
                #:hebrew-calendar-elapsed-days
                #:hebrew-epoch
                #:hebrew-from-absolute
                #:hebrew-leap-year
                #:hebrew-month-name
                #:hebrew-new-year
                #:last-day-of-hebrew-month
                #:last-month-of-hebrew-year
                #:long-heshvan
                #:mean-hebrew-year
                #:short-kislev)
  (:import-from #:calendar/mayan
                #:*mayan-haab-at-epoch*
                #:*mayan-tzolkin-at-epoch*
                #:absolute-from-mayan-long-count
                #:mayan-days-before-absolute-zero
                #:mayan-haab-difference
                #:mayan-haab-from-absolute
                #:mayan-haab-on-or-before
                #:mayan-haab-tzolkin-on-or-before
                #:mayan-long-count-from-absolute
                #:mayan-tzolkin-difference
                #:mayan-tzolkin-from-absolute
                #:mayan-tzolkin-on-or-before)
  (:import-from #:calendar/french
                #:absolute-from-french
                #:french-epoch
                #:french-from-absolute
                #:french-last-day-of-month
                #:french-leap-year)
  (:import-from #:calendar/old-hindu
                #:absolute-from-old-hindu-lunar
                #:absolute-from-old-hindu-solar
                #:lunar-longitude
                #:lunar-phase
                #:lunar-sidereal-month
                #:lunar-synodic-month
                #:new-moon
                #:old-hindu-lunar-from-absolute
                #:old-hindu-lunar-precedes
                #:old-hindu-solar-from-absolute
                #:solar-longitude
                #:solar-month
                #:solar-sidereal-year
                #:zodiac)
  (:import-from #:calendar/holidays
                #:advent
                #:christmas
                #:daylight-savings-end
                #:daylight-savings-start
                #:easter
                #:eastern-orthodox-christmas
                #:epiphany
                #:hebrew-birthday
                #:independence-day
                #:islamic-date
                #:labor-day
                #:memorial-day
                #:mulad-al-nabi
                #:nicaean-rule-easter
                #:passover
                #:pentecost
                #:purim
                #:ta-anit-esther
                #:tisha-b-av
                #:yahrzeit
                #:yom-kippur)
  (:import-from #:calendar/solar
                #:*default-candle-minutes*
                #:*default-havdalah-opinion*
                #:*havdalah-opinions*
                #:*solar-error*
                #:*sunset-depression*
                #:candle-lighting
                #:candle-lighting-at
                #:copy-location
                #:havdalah
                #:havdalah-at
                #:havdalah-opinion
                #:location
                #:location-latitude
                #:location-longitude
                #:location-name
                #:location-p
                #:location-timezone
                #:make-location
                #:sunrise
                #:sunrise-at
                #:sunrise-sunset
                #:sunrise-sunset-at
                #:sunrise-sunset-ut
                #:sunset
                #:sunset-at)
  (:import-from #:calendar/rest-days
                #:*festival-days*
                #:*israel*
                #:candle-lighting-for
                #:chol-hamoed
                #:chol-hamoed-p
                #:festival-day
                #:havdalah-for
                #:next-rest-day
                #:observance-bounds
                #:rest-day-name
                #:rest-day-p
                #:shabbat-day-p
                #:yom-tov
                #:yom-tov-p)
  (:reexport
   #:calendar/utils
   #:calendar/gregorian
   #:calendar/iso
   #:calendar/julian
   #:calendar/islamic
   #:calendar/hebrew
   #:calendar/mayan
   #:calendar/french
   #:calendar/old-hindu
   #:calendar/holidays
   #:calendar/solar
   #:calendar/rest-days))

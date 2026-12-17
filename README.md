# mod_exchange_rates

Currency exchange rates for Zotonic.

The module fetches [ECB daily reference rates](https://www.ecb.europa.eu/stats/eurofxref/eurofxref-daily.xml)
and supplements them with [Frankfurter v2](https://frankfurter.dev/) blended rates
for AED, ALL, BHD, BSD, CLP, COP, DOP, DZD, GEL, LKR, MAD, NGN, OMR, PYG, SAR, TTD and XOF.
ECB rates take precedence. All rates are stored as currency units per USD.

Rates refresh at startup and every 12 hours. If a feed fails, the module keeps
previously stored rates and still updates currencies from the other feed.
No API key is required.

## Reverse dependency check results

Check status summary:
                  ERROR OK
  Source packages     0  1
  Reverse depends     1  5

Check results summary:
Luminescence ... OK
rdepends_BayLum ... ERROR
* checking examples ... ERROR
rdepends_OSLdecomposition ... OK
rdepends_RLumModel ... OK
rdepends_RLumShiny ... OK
rdepends_sandbox ... OK
rdepends_xlum ... OK


One of the reverse dependency checks (for BayLum) currently fails.
This is caused by a change to the default value of the `fastForward` option in
function `read_BIN2R()`. The fix is already part of the BayLum repository
(https://github.com/crp2a/BayLum/commit/0d964bbfaa4250c2a376aa3259a2b3a02f0a75b9)
and asked the maintainers about 4 weeks ago to make a new release
(https://github.com/crp2a/BayLum/issues/36).
I think this should be enough evidence of our due diligence, and that
Luminescence 1.4.0 should be accepted to CRAN.

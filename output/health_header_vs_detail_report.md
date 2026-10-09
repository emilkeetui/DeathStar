# Header vs. Detail Comparison — Professional (SV1) Billing, 2018 H1

*Generated 2026-08-23 17:42:39 by `20_compare_header_detail.py`*

## Answers

**Q1 — Same number of visits?** **Yes.** Both files describe the same ~1,287,696 bills over 2018 H1 (bill-count parity 0.03%, join rate 99.97%). The detail file's 3,295,844 rows are service lines, ~2.56 per bill, not extra visits.

**Q2 — Which is more accurate at matching ZIP codes?** The header is the only file with a ZIP at all (T0d — the detail file has zero geographic columns). Header (P1) matches 96.56% of bills to an era-strict ZCTA on `zip_home`; the detail file's effective rate through the join (join rate x header rate) is ~96.53%, vs. its measured line-weighted rate of 96.53%. Line-weighting changes the match rate by -0.03 pp — geographically equivalent; choose the file on other grounds.

**Q3 — Which is more accurate at matching commuting zones?** Same structure at stage 6 (CZ resolution): header `zip_home` resolves 96.83% of bills to a CZ, higher than the era-strict ZCTA rate of 96.56%, consistent with the vintage-union crosswalk being a strict superset of the era-strict match.

## Run metadata

- Window: 2018-01-01 .. 2018-06-30
- Header file: `Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv` (5.29 GB, mtime Tue Mar 17 09:55:16 2026)
- Detail file: `Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_jan2018-jun2018.csv` (678.7 MB, mtime Sun Aug 23 13:24:32 2026)
- Header rows read: 26,866,844; detail rows read: 3,295,844
- Mode: FULL

## T1 — Volume

- n_header_bills = 1,287,696
- n_detail_lines = 3,295,844
- n_detail_bills = 1,288,104
- lines_per_bill: mean=2.559, median=2.0, p90=5.0, p99=11.0, max=335
- Daily correlation (header bills vs. detail bills): pearson=1.0000, spearman=1.0000
- Daily ratio (detail/header bills): mean=1.001, min=1.000, max=1.019
- Days with header>0 but detail=0: 0; days with detail>0 but header=0: 0
- T1h bill-count parity: 0.032%

The header is one row per **bill**; the detail is one row per **service line**. The detail file has ~2.6x more rows than the header over the same period, and this is **not** more visits — it is the same bills decomposed into procedures.

### Monthly volume

```
         n_header_bills  n_detail_bills  n_detail_lines  n_detail_lines_by_svcdate
month                                                                             
2018-01          208796          208860          527562                     514628
2018-02          200309          200363          512980                     510513
2018-03          218139          218204          557034                     556849
2018-04          215916          215991          557626                     554999
2018-05          230300          230374          591144                     592675
2018-06          214236          214312          549498                     547822
```

## T2 — Linkage

- Join rate: 99.968% of bills, 99.961% of lines
- Reverse coverage: 99.999% of header-window bills have >=1 detail line
- Duplicates: 0 dup Bill Detail ID, 188 dup (Bill ID, Line Number), 0 exact-duplicate detail rows, 0 dup header Bill ID in window
- Orphans: 415 detail bills not in header window; 0 found elsewhere in the historical header; 415 (0.032%) absent everywhere
- Amount reconciliation (charge): exact=99.77%, within $0.01=99.77%, median|diff|=$0.0000, p95|diff|=$0.0000, truncated=0.23%
- Amount reconciliation (paid): exact=99.44%, within $0.01=99.44%, median|diff|=$0.0000, p95|diff|=$0.0000, truncated=0.55%
- Unique Bill ID Number <-> Bill ID: NOT 1:1 — see plan §4 T2f caveat

## T3 — Geographic matchability (the core deliverable)

### The ladder, every path x geo

```
test               path          geo        unit  stage1_total  stage2_raw_nonmissing  stage3_valid_zip5  stage4_zcta510  stage5_zcta_union  stage6_cz_resolved
 T3a   P1_header_direct     zip_home header_bill       1287696                1287696            1287694         1243377            1246910             1246910
 T3b   P1_header_direct      zip_fac header_bill       1287696                1287646            1287626         1199798            1202890             1202890
 T3g   P1_header_direct zip_employer header_bill       1287696                 676736             676664          458056             466560              466560
 T3c P2_detail_via_join     zip_home detail_line       3295844                3294566            3294562         3181385            3191081             3191081
 T3c P2_detail_via_join      zip_fac detail_line       3295844                3294246            3294219         3047336            3054325             3054325
```

### T3d — line-weighting result

```
     geo              stage  bill_weighted_pct  line_weighted_pct   diff_pp  material_gte_0.5pp
zip_home     stage4_zcta510          96.558272          96.527172 -0.031100               False
zip_home stage6_cz_resolved          96.832638          96.821360 -0.011277               False
 zip_fac     stage4_zcta510          93.174010          92.459959 -0.714051                True
 zip_fac stage6_cz_resolved          93.414129          92.672014 -0.742115                True
```

Mean lines/bill — ZCTA-matched(home)=2.559, unmatched=2.559

### T3e — top 25 unmatched ZIPs by path

**P1 header zip_home**

```
 zip5    n  known_tdi_pobox  out_of_state
78599 1448            False         False
88081  793            False          True
75033  774            False         False
88063  742            False          True
88021  664            False          True
71854  654            False          True
78540  328            False         False
76096  294            False         False
79760  285            False         False
77522  251            False         False
88008  228            False          True
70592  194            False          True
75106  186            False         False
75053  184            False         False
88240  182            False          True
78156  181            False         False
77347  167            False         False
78691  161            False         False
78760  156            False         False
75138  152            False         False
78765  146            False         False
78853  144            False         False
75429  143            False         False
77268  137            False         False
78364  137            False         False
```

**P1 header zip_fac**

```
 zip5    n  known_tdi_pobox  out_of_state
75267 5699            False         False
04915 5188            False          True
75284 4478             True         False
30374 3653            False          True
30384 3350            False          True
77210 2393             True         False
75320 1908            False         False
91016 1418            False          True
79430 1392            False         False
75395 1308            False         False
53278 1246            False          True
33613 1108            False          True
77555 1081             True         False
75261  955            False         False
80112  897            False          True
92127  824            False          True
45263  804            False          True
92121  712            False          True
75265  694            False         False
75303  639            False         False
11743  599            False          True
27520  567            False          True
75373  542            False         False
33619  514            False          True
30084  497            False          True
```

**P2 detail-via-join zip_home**

```
 zip5    n  known_tdi_pobox  out_of_state
78599 4129            False         False
88081 2478            False          True
75033 2315            False         False
88063 2222            False          True
71854 1669            False          True
88021 1630            False          True
78540 1016            False         False
76096  798            False         False
79760  733            False         False
88008  724            False          True
77522  672            False         False
88240  450            False          True
70592  438            False          True
78364  435            False         False
36544  425            False          True
75053  421            False         False
75138  415            False         False
78760  408            False         False
88011  405            False          True
74701  397            False          True
78691  389            False         False
77347  382            False         False
88001  380            False          True
75106  377            False         False
78156  368            False         False
```

**P2 detail-via-join zip_fac**

```
 zip5     n  known_tdi_pobox  out_of_state
75267 20625            False         False
91016 13764            False          True
04915 11329            False          True
30384 10688            False          True
30374  8277            False          True
75284  7447             True         False
55112  7160            False          True
75320  6013            False         False
77210  5430             True         False
92127  5108            False          True
33613  4847            False          True
53278  3960            False          True
75395  2618            False         False
75261  2152            False         False
37230  2025            False          True
80112  2010            False          True
30084  1947            False          True
45263  1920            False          True
77555  1909             True         False
44087  1824            False          True
30329  1787            False          True
92121  1761            False          True
79430  1730            False         False
78553  1723            False         False
50701  1588            False          True
```

### T3f — cross-check against tx_zcta_daily_panel.parquet

panel_home_sum=1,243,377 vs stage4_home — MATCH; panel_fac_sum=1,199,798 vs stage4_fac — MATCH

## T4 — Place of service

- 0.14% of bills have lines spanning more than one distinct POS code
- 90.41% of detail lines carry an NPI, 36,594 distinct NPIs, 99.93% of bills use a single NPI across all lines (NPI->location requires an NPPES crosswalk, not adopted — plan §1.8)

### POS distribution (lines)
```
pos
11     2627035
20      115906
21       99957
22       94859
12       85057
81       79687
23       77802
24       48034
41       19684
49       16477
72        6647
19        5860
62        5495
61        3053
42        2836
99        2364
26        1771
31        1176
13         564
15         499
01         437
32         325
50          53
71          43
02          36
65          32
18          28
NaN         22
51          22
14          18
25          16
04           7
07           6
05           6
52           4
53           3
34           3
03           3
17           3
10           3
45           3
48           2
16           1
92           1
33           1
56           1
09           1
06           1
```

### POS distribution (modal per bill)
```
pos_modal
11     995017
22      56344
20      51047
23      50453
21      34373
12      33147
24      20979
81      19422
49       6032
41       5908
72       4502
19       3854
62       2196
26       1019
61        819
31        761
99        722
42        665
13        265
01        203
32        139
15         73
65         31
02         28
50         21
18         18
25         10
14          9
71          7
04          7
51          5
07          4
05          3
53          2
10          2
NaN         2
03          2
34          2
17          2
52          2
92          1
56          1
45          1
06          1
48          1
09          1
33          1
```

### T4c/T4d — agreement and facility-ZIP match rate by modal POS

```
pos_modal                                    label  n_bills  pct_of_bills  agreement_rate_zip_home_eq_fac_pct  zip_fac_stage4_match_rate_pct
       11                                   Office   994917     77.263885                            9.229313                      95.791609
       22            On Campus-Outpatient Hospital    56335      4.374899                            6.544777                      91.000266
       20                     Urgent Care Facility    51040      3.963696                           14.292712                      82.766458
       23                Emergency Room - Hospital    50266      3.903588                           14.268094                      89.848009
       21                       Inpatient Hospital    34367      2.668894                            3.078535                      91.544214
       12                                     Home    33049       2.56654                           34.040364                      70.111047
       24               Ambulatory Surgical Center    20976      1.628967                            4.934211                      94.779748
       81                   Independent Laboratory    19421      1.508208                            1.858813                      51.464909
       49                       Independent Clinic     6029      0.468204                           10.864157                      94.294244
       41                         Ambulance - Land     5907      0.458729                           10.631454                      72.202472
       72                      Rural Health Clinic     4502      0.349619                           49.067081                      93.069747
       19                                      NaN     3854      0.299296                            3.762325                      89.647120
       62                                      NaN     2196      0.170538                            7.559199                      98.132969
       26                                      NaN     1019      0.079134                            0.098135                      99.803729
       61                                      NaN      819      0.063602                            2.442002                      90.109890
       31                 Skilled Nursing Facility      761      0.059098                            5.387648                      94.218134
       99                   Other Place of Service      722       0.05607                            7.063712                      19.390582
       42                                      NaN      665      0.051643                            8.872180                      75.338346
       13                                      NaN      265       0.02058                           17.358491                      99.622642
       01                                      NaN      203      0.015765                            8.866995                      57.142857
       32                         Nursing Facility      139      0.010795                           24.460432                      80.575540
       15                                      NaN       73      0.005669                            0.000000                      98.630137
       65                                      NaN       31      0.002407                           38.709677                      93.548387
       02                                      NaN       28      0.002174                           17.857143                      96.428571
       50        Federally Qualified Health Center       21      0.001631                           38.095238                      61.904762
       18                                      NaN       18      0.001398                            0.000000                      83.333333
       25                                      NaN       10      0.000777                           10.000000                      90.000000
       14                                      NaN        9      0.000699                            0.000000                      66.666667
       04                                      NaN        7      0.000544                            0.000000                      85.714286
       71      State or Local Public Health Clinic        7      0.000544                           28.571429                      85.714286
       51                                      NaN        5      0.000388                           40.000000                     100.000000
       07                                      NaN        4      0.000311                            0.000000                      75.000000
       05                                      NaN        3      0.000233                            0.000000                      66.666667
       10                                      NaN        2      0.000155                            0.000000                     100.000000
       52                                      NaN        2      0.000155                            0.000000                     100.000000
       34                                      NaN        2      0.000155                            0.000000                     100.000000
       03                                      NaN        2      0.000155                           50.000000                     100.000000
       17                                      NaN        2      0.000155                            0.000000                      50.000000
       53           Community Mental Health Center        2      0.000155                          100.000000                       0.000000
       06                                      NaN        1      0.000078                            0.000000                     100.000000
       09                                      NaN        1      0.000078                            0.000000                     100.000000
       33                                      NaN        1      0.000078                            0.000000                     100.000000
       56 Psychiatric Residential Treatment Center        1      0.000078                            0.000000                     100.000000
       45                                      NaN        1      0.000078                          100.000000                     100.000000
       48                                      NaN        1      0.000078                            0.000000                     100.000000
       92                                      NaN        1      0.000078                            0.000000                     100.000000
```

## T5 — Date semantics

- Service-date lag (days, svc_from - selection date): min=0, p1=0, p25=0, median=0, p75=0, p99=26, max=1890; negative=0.000%, >365d=0.022%, >1000d=0.002%
- 96.32% of bills have all lines on one service date; span median=0d, p90=0d, p99=12d, max=1890d
- Service-line date-order violation rate (To < From): 0.0001%
- Re-counted by service date vs. selection date: corr=0.9988, mean|daily diff|=375.2, 0.56% of the selection-date cohort has a service date outside the window

### Day-of-week profile
```
day  n_by_selection_date  n_by_service_date
Mon               649507             630243
Tue               642348             630695
Wed               666242             670297
Thu               678333             681559
Fri               573995             577786
Sat                58842              58966
Sun                26577              27940
```

## Limitations

- This comparison covers 6 months of professional (SV1) data only.
- Institutional (SV2) has no detail file in the raw-data folder and was not tested; do not assume this result generalizes to SV2.
- NPI->location (P3) was not attempted — it requires an NPPES crosswalk, which plan §1.8 does not authorize adopting without user approval.
- No external ZIP->ZCTA, ZIP->county, or NPI->address crosswalk was downloaded or invented.

## Recommendation

Keep the **header** as the geography source for the panel, and treat the **detail** file as the source for (a) real service dates (T5d/T5e), (b) place-of-service (T4), and (c) procedure/HCPCS-based visit typing — none of which the header can provide. This recommendation stands unless a test above contradicts it.

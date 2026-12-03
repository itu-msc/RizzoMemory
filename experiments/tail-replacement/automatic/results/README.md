# Automatic tail replacement timing

Tail replacement reduces every dense core median and p95 in the 36 matched comparisons. Dense core ratios range between 0.371 and 0.655 for medians and between 0.384 and 0.717 for p95. All 24 Node and Chromium dense total median and p95 comparisons also improve. At 1,280 rows, ready-f1-t1 has core medians 0.389/0.394 times the prior native product, 0.441/0.442 times the Node product, and 0.440/0.467 times the Chromium product. These are combined changes, not the isolated tail effect.

Controls are not uniformly unchanged in timing. Node tail-on core is slower in 47 of 48 non-dense comparisons. Chromium and native controls have adverse medians and p95 values too. All observations remain in the data. The separate count experiment records zero replacements in these controls; elapsed measurements do not establish the cause of the differences.

## Design and evidence

The completed run at 2026-12-03 05:33:20 to 05:34:19 local time has two serial blocks, forward then reverse. Each block runs native, Node, and Chromium in that order. Native rotates the eight mode names by case index. Node rotates JS plus eight Wasm engines by case and replay index. Chromium rotates the paired JS and Wasm pages within each bundle. Each measured case has three unrecorded precondition replays and 21 retained warm samples. Native uses monotonic nanoseconds around apply; Node and Chromium record core, bridge, total and outer milliseconds. The warm samples exclude reset, setup and disposal. Median is the 11th sorted sample and nearest-rank p95 is the 20th. No pooling or sample removal.

The eight modes in forward order are product-ready, product-scan, ready-f1-t0, ready-f1-t1, scan-f1-t0, scan-f1-t1, ready-f0-t0, ready-f0-t1. Reverse uses the exact reverse. f is delay fusion, t is tail replacement. Ready has scheduler/flags 4/11; scan has 0/1. Both product modes have neither scalar continuation specialization nor fusion. All six new modes have automatic scalar-int specialization, typed off, hybrid reuse, perceus off, list both and destination enabled. Tail on/off holds scheduler, C, runtime inputs and fusion fixed. Comparing to product-ready or product-scan holds scheduler fixed but includes the compiler/runtime changes. The fusion comparison holds tail and scheduler fixed. No scan without fusion was included.

The prior product generated C and counted C, exact prior Wasm and loaders, native runtime headers, host, and JS source match the separate continuation-allocation archive. Native was rebuilt against the old sources before timing, not assumed to be the new compiler with flags off. The product compiler pin is 966f97f9eb490d6582877c2b299e084f88e9c874, the source pin is 7f8980f9f6bacd38d9bd1356e018d1415f64deb8. The new compiler SHA-256 is 26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769. All six new modes use the same generated C SHA-256 e88375ef6a23735cdf1703a46001046a3808c13697094be5fa2d767a9b39f039. All use the same workbook, JS source and frontend. The ten binary fixture hashes match the prior archive. The native, Node and browser oracle reports bind the production and counted artifacts; only production artifacts were timed. Node oracle digest is 99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e and Chromium DOM digest is 3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31.

The analysis checks every member of the existing automatic, browser and prior archives, actual live input hashes, production and counted binary hashes, native per-mode verification digests, Node and DOM oracle results, browser bundle and frontend hashes, trace and reset identity, case and mode order, and raw batch and summary arithmetic. Node 24.21.0, Chromium 159.0.8154.6, Vite 8.4.0, AMD Ryzen 5 8600G, six logical CPUs. The recorded load average changed from 1.70 to 2.24 to 1.82 during the run. The data do not isolate system or compilation-layout effects.

## Absolute dense and sparse results

Core milliseconds per complete trace. Every cell is forward median/p95; reverse median/p95. Tables round to three decimal places. Unrounded summaries for every engine, case and metric are in [stats.csv](stats/stats.csv). 

### Dense

| Target | Rows | product-ready | product-scan | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 0.150/0.155; 0.153/0.163 | 0.147/0.181; 0.144/0.181 | 0.104/0.109; 0.107/0.125 | 0.046/0.060; 0.050/0.061 | 0.117/0.147; 0.111/0.115 | 0.063/0.067; 0.065/0.081 | 0.126/0.136; 0.125/0.136 | 0.056/0.061; 0.046/0.064 |
| native | 1280 | 1.999/2.068; 1.986/2.157 | 1.560/1.597; 1.632/2.150 | 1.390/1.447; 1.395/1.488 | 0.777/0.826; 0.782/0.932 | 1.189/1.236; 1.283/1.319 | 0.663/0.698; 0.692/0.717 | 1.634/1.710; 1.699/2.025 | 0.730/0.777; 0.731/0.778 |
| node | 128 | 0.275/0.301; 0.281/0.307 | 0.300/0.344; 0.308/0.331 | 0.187/0.223; 0.192/0.213 | 0.107/0.123; 0.111/0.127 | 0.222/0.250; 0.225/0.246 | 0.125/0.138; 0.125/0.141 | 0.224/0.246; 0.230/0.249 | 0.107/0.126; 0.104/0.122 |
| node | 1280 | 2.991/3.079; 3.164/3.350 | 3.156/3.183; 3.035/3.073 | 2.333/2.377; 2.370/2.444 | 1.318/1.413; 1.400/1.453 | 2.223/2.265; 2.277/2.403 | 1.222/1.245; 1.219/1.272 | 2.694/2.780; 2.692/2.775 | 1.282/1.339; 1.283/1.378 |
| chromium | 128 | 0.300/0.345; 0.305/0.415 | 0.320/0.395; 0.325/0.425 | 0.210/0.265; 0.225/0.270 | 0.135/0.165; 0.125/0.165 | 0.275/0.315; 0.290/0.320 | 0.135/0.165; 0.135/0.185 | 0.270/0.320; 0.235/0.305 | 0.125/0.150; 0.130/0.160 |
| chromium | 1280 | 3.310/3.505; 3.370/3.770 | 3.015/3.300; 3.000/3.405 | 2.540/3.375; 2.405/2.825 | 1.455/1.765; 1.575/2.025 | 2.340/2.635; 2.435/2.585 | 1.370/1.510; 1.305/1.445 | 2.885/3.170; 2.840/3.240 | 1.365/1.520; 1.370/1.735 |

### Sparse

| Target | Rows | product-ready | product-scan | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 0.036/0.039; 0.035/0.037 | 0.253/0.267; 0.256/0.274 | 0.032/0.038; 0.031/0.032 | 0.032/0.040; 0.031/0.038 | 0.248/0.295; 0.251/0.312 | 0.250/0.317; 0.254/0.261 | 0.036/0.042; 0.036/0.038 | 0.038/0.045; 0.036/0.043 |
| native | 1280 | 0.039/0.052; 0.041/0.046 | 2.773/2.866; 2.622/2.738 | 0.036/0.040; 0.036/0.040 | 0.036/0.037; 0.037/0.041 | 2.694/2.802; 2.557/2.596 | 2.698/2.758; 2.579/3.237 | 0.049/0.055; 0.040/0.041 | 0.041/0.046; 0.040/0.041 |
| node | 128 | 0.074/0.128; 0.075/0.099 | 0.420/0.508; 0.412/0.429 | 0.070/0.109; 0.071/0.090 | 0.076/0.111; 0.076/0.094 | 0.414/0.441; 0.415/0.432 | 0.423/0.456; 0.422/0.440 | 0.074/0.121; 0.075/0.115 | 0.080/0.105; 0.078/0.096 |
| node | 1280 | 0.072/0.079; 0.076/0.084 | 3.815/3.881; 3.799/3.923 | 0.070/0.078; 0.071/0.081 | 0.073/0.081; 0.075/0.084 | 3.881/3.942; 3.835/3.954 | 3.888/3.951; 3.876/3.985 | 0.072/0.081; 0.074/0.081 | 0.075/0.083; 0.078/0.084 |
| chromium | 128 | 0.105/0.170; 0.110/0.165 | 0.435/0.525; 0.440/0.560 | 0.100/0.145; 0.095/0.150 | 0.120/0.185; 0.090/0.135 | 0.440/0.530; 0.460/0.610 | 0.445/0.550; 0.445/0.625 | 0.100/0.170; 0.105/0.145 | 0.105/0.155; 0.105/0.145 |
| chromium | 1280 | 0.095/0.115; 0.105/0.135 | 3.890/4.115; 3.890/4.225 | 0.085/0.120; 0.095/0.120 | 0.105/0.130; 0.090/0.120 | 3.865/4.005; 3.900/4.390 | 3.975/4.240; 3.910/4.180 | 0.095/0.115; 0.090/0.120 | 0.105/0.135; 0.100/0.125 |

## Matched comparison ratios

Each cell is forward median/p95; reverse median/p95, candidate divided by its reference. Values below 1 favor the candidate. These are ratios of separately computed summaries, not sample-wise ratios. All comparisons and unrounded values are retained in [ratios.csv](stats/ratios.csv).

### Dense core tail on/off

| Target | Rows | Ready f1 | Scan f1 | Ready f0 |
| --- | --- | --- | --- | --- |
| native | 128 | 0.448/0.551; 0.467/0.491 | 0.538/0.457; 0.587/0.700 | 0.450/0.448; 0.371/0.471 |
| native | 1280 | 0.559/0.571; 0.561/0.626 | 0.558/0.565; 0.539/0.544 | 0.447/0.454; 0.430/0.384 |
| node | 128 | 0.573/0.550; 0.578/0.596 | 0.562/0.553; 0.557/0.573 | 0.476/0.511; 0.451/0.490 |
| node | 1280 | 0.565/0.595; 0.591/0.595 | 0.550/0.550; 0.535/0.530 | 0.476/0.482; 0.477/0.496 |
| chromium | 128 | 0.643/0.623; 0.556/0.611 | 0.491/0.524; 0.466/0.578 | 0.463/0.469; 0.553/0.525 |
| chromium | 1280 | 0.573/0.523; 0.655/0.717 | 0.585/0.573; 0.536/0.559 | 0.473/0.479; 0.482/0.535 |

### Dense core versus prior product

| Target | Rows | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 0.691/0.702; 0.700/0.769 | 0.309/0.387; 0.327/0.378 | 0.799/0.809; 0.768/0.637 | 0.430/0.370; 0.451/0.446 | 0.836/0.877; 0.818/0.836 | 0.376/0.393; 0.303/0.394 |
| native | 1280 | 0.695/0.699; 0.703/0.690 | 0.389/0.399; 0.394/0.432 | 0.762/0.774; 0.786/0.613 | 0.425/0.437; 0.424/0.334 | 0.817/0.827; 0.856/0.939 | 0.365/0.376; 0.368/0.361 |
| node | 128 | 0.680/0.742; 0.683/0.694 | 0.390/0.408; 0.395/0.414 | 0.740/0.727; 0.728/0.744 | 0.416/0.402; 0.406/0.427 | 0.815/0.818; 0.819/0.812 | 0.388/0.418; 0.369/0.398 |
| node | 1280 | 0.780/0.772; 0.749/0.730 | 0.441/0.459; 0.442/0.434 | 0.705/0.712; 0.750/0.782 | 0.387/0.391; 0.402/0.414 | 0.901/0.903; 0.851/0.829 | 0.429/0.435; 0.406/0.411 |
| chromium | 128 | 0.700/0.768; 0.738/0.651 | 0.450/0.478; 0.410/0.398 | 0.859/0.797; 0.892/0.753 | 0.422/0.418; 0.415/0.435 | 0.900/0.928; 0.770/0.735 | 0.417/0.435; 0.426/0.386 |
| chromium | 1280 | 0.767/0.963; 0.714/0.749 | 0.440/0.504; 0.467/0.537 | 0.776/0.798; 0.812/0.759 | 0.454/0.458; 0.435/0.424 | 0.872/0.904; 0.843/0.859 | 0.412/0.434; 0.407/0.460 |

### Sparse core tail on/off

| Target | Rows | Ready f1 | Scan f1 | Ready f0 |
| --- | --- | --- | --- | --- |
| native | 128 | 0.999/1.042; 1.002/1.177 | 1.009/1.077; 1.014/0.836 | 1.055/1.082; 1.015/1.114 |
| native | 1280 | 0.997/0.942; 1.018/1.049 | 1.002/0.984; 1.008/1.247 | 0.837/0.834; 1.001/1.006 |
| node | 128 | 1.091/1.018; 1.070/1.051 | 1.021/1.034; 1.017/1.019 | 1.078/0.873; 1.045/0.830 |
| node | 1280 | 1.051/1.036; 1.066/1.043 | 1.002/1.002; 1.011/1.008 | 1.041/1.018; 1.053/1.042 |
| chromium | 128 | 1.200/1.276; 0.947/0.900 | 1.011/1.038; 0.967/1.025 | 1.050/0.912; 1.000/1.000 |
| chromium | 1280 | 1.235/1.083; 0.947/1.000 | 1.028/1.059; 1.003/0.952 | 1.105/1.174; 1.111/1.042 |

### Sparse core versus prior product

| Target | Rows | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 0.879/0.990; 0.881/0.865 | 0.878/1.032; 0.883/1.018 | 0.977/1.101; 0.981/1.139 | 0.986/1.186; 0.995/0.952 | 0.998/1.084; 1.005/1.033 | 1.053/1.172; 1.020/1.151 |
| native | 1280 | 0.912/0.768; 0.880/0.857 | 0.909/0.724; 0.895/0.899 | 0.971/0.978; 0.975/0.948 | 0.973/0.962; 0.983/1.183 | 1.242/1.065; 0.964/0.887 | 1.039/0.888; 0.965/0.892 |
| node | 128 | 0.946/0.849; 0.941/0.905 | 1.032/0.864; 1.008/0.951 | 0.985/0.868; 1.007/1.007 | 1.006/0.897; 1.024/1.025 | 0.999/0.941; 0.998/1.164 | 1.077/0.822; 1.043/0.966 |
| node | 1280 | 0.971/0.989; 0.935/0.956 | 1.021/1.024; 0.997/0.997 | 1.017/1.016; 1.009/1.008 | 1.019/1.018; 1.020/1.016 | 1.009/1.027; 0.976/0.958 | 1.049/1.045; 1.027/0.998 |
| chromium | 128 | 0.952/0.853; 0.864/0.909 | 1.143/1.088; 0.818/0.818 | 1.011/1.010; 1.045/1.089 | 1.023/1.048; 1.011/1.116 | 0.952/1.000; 0.955/0.879 | 1.000/0.912; 0.955/0.879 |
| chromium | 1280 | 0.895/1.043; 0.905/0.889 | 1.105/1.130; 0.857/0.889 | 0.994/0.973; 1.003/1.039 | 1.022/1.030; 1.005/0.989 | 1.000/1.000; 0.857/0.889 | 1.105/1.174; 0.952/0.926 |


The fused tail-off modes estimate the combined scalar + fusion change against product, not tail replacement. At 1,280 rows ready-f1-t0 improves core median by 29.7 to 30.5% native, 22.0 to 25.1% Node, and 23.3 to 28.6% Chromium. Scan-f1-t0 separately improves by 21.4 to 23.8% native, 25.0 to 29.5% Node and 18.8 to 22.4% Chromium. The same-scheduler comparison between ready-f0-t0 and product-ready instead omits delay fusion. These changes cannot be separated into individual cycle costs from elapsed ratios.

### Dense total ratios and fusion interaction

The dense total tail on/off ratios for Node and Chromium are below. 
| Target | Rows | Ready f1 | Scan f1 | Ready f0 |
| --- | --- | --- | --- | --- |
| node | 128 | 0.582/0.588; 0.584/0.615 | 0.583/0.553; 0.571/0.596 | 0.490/0.521; 0.469/0.522 |
| node | 1280 | 0.567/0.596; 0.593/0.596 | 0.552/0.551; 0.536/0.530 | 0.477/0.483; 0.478/0.508 |
| chromium | 128 | 0.678/0.704; 0.672/0.732 | 0.548/0.630; 0.627/0.728 | 0.580/0.585; 0.667/0.671 |
| chromium | 1280 | 0.596/0.533; 0.669/0.744 | 0.602/0.587; 0.552/0.578 | 0.490/0.493; 0.495/0.547 |


Core fusion on/off ratios for ready, plus the interaction (tail on/off with fusion on divided by tail on/off with fusion off). A ratio above 1 in the interaction indicates a smaller proportional tail benefit with fusion already enabled.
| Target | Rows | Tail off | Tail on | Tail ratio f1/f0 |
| --- | --- | --- | --- | --- |
| native | 128 | 0.826/0.801; 0.856/0.920 | 0.823/0.986; 1.077/0.959 | 0.996/1.230; 1.259/1.043 |
| native | 1280 | 0.850/0.846; 0.821/0.735 | 1.064/1.064; 1.070/1.197 | 1.251/1.257; 1.303/1.629 |
| node | 128 | 0.835/0.907; 0.835/0.855 | 1.006/0.976; 1.069/1.040 | 1.205/1.077; 1.280/1.216 |
| node | 1280 | 0.866/0.855; 0.880/0.881 | 1.028/1.055; 1.091/1.055 | 1.187/1.234; 1.239/1.198 |
| chromium | 128 | 0.778/0.828; 0.957/0.885 | 1.080/1.100; 0.962/1.031 | 1.389/1.328; 1.004/1.165 |
| chromium | 1280 | 0.880/1.065; 0.847/0.872 | 1.066/1.161; 1.150/1.167 | 1.211/1.091; 1.358/1.339 |

At 1,280 rows the fused tail-on ready core median is slower than unfused tail-on ready in both orders on all three targets: 6.4/7.0% native, 2.8/9.1% Node, and 6.6/15.0% Chromium. The p95 comparisons are also adverse. The small case is mixed, including native forward 0.823 and Chromium reverse 0.962, and small Node/Chromium total ratios range around parity. This is evidence of a measured interaction, not proof that disabling fusion is generally preferable. The two modes have distinct generated machine code and different remaining work. The count experiment found four allocation/free calls and 12 actual RC writes removed per hit with fusion, and five allocation/free calls and 13 actual RC writes without fusion. Those counts are not measured CPU cycles. No time is attributed to individual allocation, RC or scheduling operations.

Ready retains a substantial advantage over scan for the non-dense workloads. The ready/scan ratios are in the CSV separately for product, fused tail-off and fused tail-on, without changing scheduler in the tail comparison.

## All controls

The table gives observed minimum and maximum ratios across both run orders and all three tail on/off comparisons, separately for each target, size and scenario. These are observed extrema, not confidence intervals. A p95 can worsen even where the median improves. 
| Target | Rows | Scenario | Tail core median | Tail core p95 | Versus product median | Versus product p95 |
| --- | --- | --- | --- | --- | --- | --- |
| native | 128 | sparse | 0.999 to 1.055 | 0.836 to 1.177 | 0.878 to 1.053 | 0.865 to 1.186 |
| native | 128 | switch | 1.002 to 1.051 | 0.873 to 1.624 | 0.919 to 1.038 | 0.792 to 1.286 |
| native | 128 | churn | 0.825 to 1.574 | 0.953 to 1.400 | 0.724 to 1.265 | 0.716 to 1.483 |
| native | 128 | diamond | 0.902 to 1.219 | 0.934 to 1.290 | 0.759 to 1.149 | 0.715 to 1.044 |
| native | 1280 | sparse | 0.837 to 1.018 | 0.834 to 1.247 | 0.880 to 1.242 | 0.724 to 1.183 |
| native | 1280 | switch | 0.985 to 1.087 | 0.880 to 1.487 | 0.745 to 1.002 | 0.627 to 1.067 |
| native | 1280 | churn | 0.922 to 1.235 | 0.816 to 1.259 | 0.911 to 1.247 | 0.928 to 1.257 |
| native | 1280 | diamond | 0.988 to 1.023 | 0.978 to 1.121 | 0.884 to 1.020 | 0.844 to 1.066 |
| node | 128 | sparse | 1.017 to 1.091 | 0.830 to 1.051 | 0.941 to 1.077 | 0.822 to 1.164 |
| node | 128 | switch | 1.008 to 1.075 | 0.975 to 1.204 | 0.953 to 1.057 | 0.889 to 1.117 |
| node | 128 | churn | 1.016 to 1.098 | 0.889 to 1.202 | 0.943 to 1.076 | 0.826 to 1.112 |
| node | 128 | diamond | 1.019 to 1.094 | 1.016 to 1.099 | 0.956 to 1.089 | 0.894 to 1.075 |
| node | 1280 | sparse | 1.002 to 1.066 | 1.002 to 1.043 | 0.935 to 1.049 | 0.956 to 1.045 |
| node | 1280 | switch | 1.001 to 1.080 | 1.006 to 1.076 | 0.941 to 1.060 | 0.948 to 1.056 |
| node | 1280 | churn | 1.001 to 1.075 | 0.970 to 1.084 | 0.957 to 1.048 | 0.912 to 1.059 |
| node | 1280 | diamond | 0.998 to 1.068 | 0.990 to 1.136 | 0.964 to 1.055 | 0.921 to 1.171 |
| chromium | 128 | sparse | 0.947 to 1.200 | 0.900 to 1.276 | 0.818 to 1.143 | 0.818 to 1.116 |
| chromium | 128 | switch | 0.875 to 1.214 | 0.875 to 1.474 | 0.933 to 1.200 | 0.783 to 1.217 |
| chromium | 128 | churn | 1.000 to 1.231 | 0.889 to 1.140 | 0.750 to 1.154 | 0.842 to 1.105 |
| chromium | 128 | diamond | 0.947 to 1.250 | 0.919 to 1.136 | 0.889 to 1.111 | 0.957 to 1.108 |
| chromium | 1280 | sparse | 0.947 to 1.235 | 0.952 to 1.174 | 0.857 to 1.105 | 0.889 to 1.174 |
| chromium | 1280 | switch | 0.944 to 1.133 | 0.913 to 1.286 | 0.937 to 1.187 | 0.952 to 1.421 |
| chromium | 1280 | churn | 0.933 to 1.250 | 0.895 to 1.235 | 0.923 to 1.154 | 0.898 to 1.167 |
| chromium | 1280 | diamond | 0.950 to 1.235 | 0.926 to 1.143 | 0.850 to 1.100 | 0.840 to 1.080 |

Other timing fields retain adverse observations as well. Across all four controls and both sizes:
| Target | Metric | Comparison | Median range (adverse count) | p95 range (adverse count) |
| --- | --- | --- | --- | --- |
| native | core | tail on/off | 0.825 to 1.574 (33/48 adverse) | 0.816 to 1.624 (30/48 adverse) |
| node | core | tail on/off | 0.998 to 1.098 (47/48 adverse) | 0.830 to 1.204 (38/48 adverse) |
| node | total | tail on/off | 0.996 to 1.117 (46/48 adverse) | 0.799 to 1.323 (35/48 adverse) |
| chromium | core | tail on/off | 0.875 to 1.250 (29/48 adverse) | 0.875 to 1.474 (30/48 adverse) |
| chromium | total | tail on/off | 0.852 to 1.227 (32/48 adverse) | 0.883 to 1.333 (31/48 adverse) |
| native | core | vs product | 0.724 to 1.265 (23/96 adverse) | 0.627 to 1.483 (41/96 adverse) |
| node | core | vs product | 0.935 to 1.089 (59/96 adverse) | 0.822 to 1.171 (53/96 adverse) |
| node | total | vs product | 0.944 to 1.111 (63/96 adverse) | 0.771 to 1.241 (56/96 adverse) |
| chromium | core | vs product | 0.750 to 1.200 (51/96 adverse) | 0.783 to 1.421 (46/96 adverse) |
| chromium | total | vs product | 0.800 to 1.189 (50/96 adverse) | 0.684 to 1.469 (40/96 adverse) |
| native | core | fusion on/off | 0.572 to 1.087 (2/32 adverse) | 0.483 to 1.183 (7/32 adverse) |
| node | core | fusion on/off | 0.920 to 1.009 (1/32 adverse) | 0.777 to 1.087 (5/32 adverse) |
| node | total | fusion on/off | 0.897 to 1.021 (2/32 adverse) | 0.631 to 1.063 (7/32 adverse) |
| chromium | core | fusion on/off | 0.824 to 1.143 (8/32 adverse) | 0.762 to 1.194 (9/32 adverse) |
| chromium | total | fusion on/off | 0.815 to 1.174 (10/32 adverse) | 0.681 to 1.216 (13/32 adverse) |
| chromium | core | js control | 0.500 to 3.000 (19/112 adverse) | 0.571 to 2.000 (45/112 adverse) |
| chromium | total | js control | 0.846 to 1.200 (35/112 adverse) | 0.706 to 1.789 (61/112 adverse) |

- Native 128 churn forward unfused tail on/off is 1.574 core median, and 128 switch forward fused ready is 1.624 core p95. The 1280 sparse forward unfused median improves to 0.837 but reverse is 1.001. These are not repeatable estimates of a benefit for that control.
- Node sparse tail-on core medians are adverse in all 12 matched comparisons, including ready fused 1.091/1.070 at 128 and 1.051/1.066 at 1280. The largest control core median is 1.098 (128 churn, reverse ready fused). The largest total p95 is 1.323 (128 sparse, forward ready unfused).
- Chromium 128 diamond forward ready fused median is 1.250; 128 switch forward ready unfused p95 is 1.474. Large sparse ready fused forward median is 1.235 versus reverse 0.947. Large diamond forward ready fused total median reaches 1.227.
- The JS-only browser controls use identical source, yet their non-dense core medians vary by factors 0.500 to 3.000 relative to product-ready's JS page, and total p95 reaches 1.789. At sparse trace durations, the approximately 0.005 ms Chromium timer step is material. Native and Node also show variation. These observations establish timing variability, not a correction factor or a reason to discard slow results.

[adverse-controls.csv](stats/adverse-controls.csv) lists every non-dense matched comparison with a median or p95 above 1, excluding Wasm/JS gap ratios. It includes bridge, outer and JS controls, as well as core and total. Some values round to 1.000 in the tables but exceed 1 in the unrounded data. No adverse observation is filtered out of the main CSV or raw reports.

## Matched JavaScript gap

Wasm/JS median ratios, forward/reverse. Node uses JS from the same block; Chromium uses the paired JS page in the same bundle. All ratios are unpooled. Each row lists all eight modes, in the original mode order. 

### Core

| Target | Rows | Scenario | product-ready | product-scan | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| node | 128 | dense | 8.934/9.413 | 9.740/10.349 | 6.076/6.433 | 3.483/3.716 | 7.211/7.539 | 4.055/4.202 | 7.279/7.705 | 3.462/3.477 |
| node | 128 | sparse | 7.892/8.062 | 44.830/44.183 | 7.464/7.589 | 8.146/8.123 | 44.178/44.484 | 45.090/45.247 | 7.885/8.046 | 8.502/8.405 |
| node | 1280 | dense | 11.708/12.430 | 12.350/11.921 | 9.132/9.309 | 5.158/5.499 | 8.701/8.945 | 4.783/4.787 | 10.544/10.576 | 5.017/5.041 |
| node | 1280 | sparse | 7.312/7.518 | 388.402/377.633 | 7.102/7.030 | 7.466/7.494 | 395.121/381.175 | 395.848/385.242 | 7.374/7.336 | 7.673/7.724 |
| chromium | 128 | dense | 8.571/8.714 | 9.143/13.000 | 6.000/6.429 | 3.857/3.571 | 9.167/9.667 | 3.857/3.857 | 7.714/6.714 | 4.167/3.714 |
| chromium | 128 | sparse | 5.250/7.333 | 29.000/22.000 | 5.000/6.333 | 8.000/6.000 | 29.333/30.667 | 29.666/17.800 | 5.000/5.250 | 7.000/5.250 |
| chromium | 1280 | dense | 22.828/21.063 | 20.100/19.355 | 15.875/16.033 | 9.700/9.844 | 16.714/16.233 | 8.563/8.700 | 19.233/19.586 | 8.806/9.133 |
| chromium | 1280 | sparse | 6.333/5.250 | 259.334/259.332 | 4.250/6.333 | 7.000/6.000 | 193.250/259.998 | 264.998/260.665 | 6.333/4.500 | 5.250/6.667 |

### Total

| Target | Rows | Scenario | product-ready | product-scan | ready-f1-t0 | ready-f1-t1 | scan-f1-t0 | scan-f1-t1 | ready-f0-t0 | ready-f0-t1 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| node | 128 | dense | 7.779/8.222 | 8.484/9.042 | 5.360/5.667 | 3.118/3.310 | 6.292/6.611 | 3.665/3.775 | 6.383/6.791 | 3.131/3.186 |
| node | 128 | sparse | 3.948/3.961 | 18.086/17.811 | 3.745/3.750 | 4.152/3.932 | 17.839/18.029 | 18.216/18.251 | 3.952/3.987 | 4.209/4.118 |
| node | 1280 | dense | 11.609/12.325 | 12.249/11.818 | 9.063/9.233 | 5.142/5.473 | 8.636/8.894 | 4.765/4.766 | 10.458/10.488 | 4.990/5.014 |
| node | 1280 | sparse | 4.090/4.211 | 172.854/168.823 | 4.012/3.973 | 4.146/4.214 | 175.956/170.312 | 176.156/172.158 | 4.193/4.063 | 4.245/4.301 |
| chromium | 128 | dense | 3.524/3.850 | 3.682/4.300 | 2.565/2.652 | 1.818/1.864 | 3.476/3.261 | 1.905/1.958 | 3.136/3.000 | 1.905/1.909 |
| chromium | 128 | sparse | 2.187/2.267 | 6.600/7.143 | 2.250/2.125 | 2.500/2.250 | 7.000/6.875 | 6.500/5.778 | 2.333/2.267 | 2.467/2.125 |
| chromium | 1280 | dense | 15.837/16.429 | 14.395/14.419 | 11.413/11.857 | 6.956/7.400 | 11.595/11.523 | 6.370/6.829 | 12.638/13.628 | 6.191/6.905 |
| chromium | 1280 | sparse | 2.067/2.357 | 56.786/53.000 | 1.933/2.062 | 2.357/2.133 | 52.667/53.067 | 54.333/56.857 | 2.214/2.214 | 2.267/2.133 |

Large dense ready-f1-t1 remains 5.158/5.499 times Node JS core and 9.700/9.844 times Chromium JS core; total ratios remain 5.142/5.473 and 6.956/7.400. Tail-off product-ready core gaps were 11.708/12.430 and 22.828/21.063. The gap narrows substantially but remains. Sparse gaps and control results do not establish JS parity.

## Reproduce analysis

[raw.tar.gz](raw.tar.gz) contains the 20 exact timing JSON reports, both mode-order files, run log, exact new compiler bytes, actual Node replay source and timing wrappers. [raw.sha256](raw.sha256) hashes every member. The independent [automatic archive](../evidence.tar.gz) and [browser archive](../browser/evidence.tar.gz) retain the actual artifacts, verification and source inputs. The prior continuation archive is read only. [verification.log](verification.log) records the checked comparisons, including live scratch byte identity and toolchain hash checks. The old compiler binary hash was checked in the live scratch toolchain, not executed. The raw reports were copied byte-for-byte.

From the repository root, recompute the analysis without running a compiler or any benchmark:

```bash
set -euo pipefail
R=$(realpath experiments/tail-replacement/automatic/results)
T=$(mktemp -d /tmp/rizzo-tail-analysis.XXXXXX)
mkdir "$T/raw" "$T/automatic" "$T/browser"
(cd "$R" && sha256sum -c SHA256SUMS)
tar xzf "$R/raw.tar.gz" -C "$T/raw"
tar xzf "$R/../evidence.tar.gz" -C "$T/automatic"
tar xzf "$R/../browser/evidence.tar.gz" -C "$T/browser"
python3 "$R/analyze.py" "$T/raw" "$T/automatic" "$T/browser" "$T/recomputed"
diff -r "$R/stats" "$T/recomputed"
rm -rf "$T"
```

[stats.csv](stats/stats.csv) contains 2,160 recomputed median/p95 pairs; [ratios.csv](stats/ratios.csv) contains 4,360 ratio pairs; [fusion.csv](stats/fusion.csv) contains 180 interaction pairs. [artifacts.csv](stats/artifacts.csv) records each timed artifact and native verification hash; [orders.csv](stats/orders.csv) records the native rotation, Node mode order, trace and reset lengths. The analysis checks the historical runner hash against archive-original.sh for the one archive script changed after the run.

For fresh replay, only during a separately confirmed quiet window, use the original pinned scratch, toolchain and dependencies. This creates new observations in a new directory and does not rewrite the original reports:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed SHEET_SAMPLES=21
S=/tmp/rizzo-tail-automatic.MVgMNq
R=experiments/tail-replacement/automatic
out="$S/tail-comparison-$(date +%s)"
"$R/timing-matrix.sh" "$S" "$out" > "$out.log" 2>&1
```

If the scratch is no longer available, use the preparation and browser registration procedure in the parent READMEs with fresh paths and the pinned compiler, prior inputs and toolchain. Verify all inputs again before timing. No rebuild or new timing was run during this analysis.

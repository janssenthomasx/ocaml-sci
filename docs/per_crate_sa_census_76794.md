# Per-crate SA volume census (xiaomao 76794, helping xiaomao)

- Source: layola13/ococ cat-sla-overwrite b54055ab78fcabd29f38058fe7603c360a694558, sla/crates 274 crates
- Frontend: test_sla.exe xiaomao-sla 9406c20 (local sla-test build); backend caliber bce7ff5 not involved in dump-sa volume
- Method: bare per-crate test_sla --dump-sa <crate entry from crate.toml, fallback src/<name>.sla for 17 crates without entry>, 4 parallel, 30s timeout, wall 132.6s
- Result: 274/274 rc=0, failed 0
- Total bare SA sum: 2985242940 bytes (2.985 GB); src total 27618715 bytes
- WARNING: bare per-crate SA includes each crate import closure, so the sum double-counts shared closure many times; it is NOT whole-program SA and NOT a partition. Ranking = closure size per crate.
- Median SA 6925145 bytes, mean 10895047, min 6097 (float_bits_util)
- top5: 390369458 bytes (13.1% of bare sum)
- top10: 672564230 bytes (22.5% of bare sum)
- top20: 1044762445 bytes (35.0% of bare sum)
- top50: 1722945195 bytes (57.7% of bare sum)
- top100: 2372486335 bytes (79.5% of bare sum)
- deepcopy glue: def bytes 20243354 (0.68% of bare sum), call-site bytes 32326367 (1.08%); per top crate def share 0.12-0.42%, so deepcopy definitions are not the SA volume driver
- dump sec sum 398.9s serial-equivalent
- buckets: {'>30MB': 21, '10-30MB': 77, '5-10MB': 68, '1-5MB': 36, '<1MB': 72}

## top20

| crate | sa_bytes | share | src_bytes | sa/src | deepcopy_def_bytes | deepcopy_def_share | deepcopy_calls | dump_sec |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| tui_app | 108729392 | 3.64% | 1636291 | 66.4x | 134292 | 0.12% | 7590 | 19.504 |
| provider_meta | 73632869 | 2.47% | 518728 | 141.9x | 130539 | 0.18% | 18305 | 10.386 |
| provider_google_inter | 72797474 | 2.44% | 352023 | 206.8x | 132090 | 0.18% | 14517 | 7.901 |
| cli | 70013605 | 2.35% | 253624 | 276.1x | 143200 | 0.20% | 5622 | 8.486 |
| agent | 65196118 | 2.18% | 105518 | 617.9x | 161738 | 0.25% | 12375 | 8.305 |
| generate_ops | 63841039 | 2.14% | 377528 | 169.1x | 126202 | 0.20% | 13854 | 7.184 |
| models_catalog | 63505923 | 2.13% | 320619 | 198.1x | 109228 | 0.17% | 13233 | 6.352 |
| tui_pixel | 54387203 | 1.82% | 364744 | 149.1x | 126202 | 0.23% | 3222 | 8.498 |
| migrations | 52589492 | 1.76% | 139798 | 376.2x | 129918 | 0.25% | 8025 | 4.247 |
| instructions | 47871115 | 1.60% | 168886 | 283.5x | 161738 | 0.34% | 9078 | 6.79 |
| oauth_exec | 46262461 | 1.55% | 298900 | 154.8x | 140783 | 0.30% | 6452 | 5.311 |
| server_gap | 44277023 | 1.48% | 214152 | 206.8x | 109228 | 0.25% | 4068 | 5.303 |
| cli_wire | 42859955 | 1.44% | 220299 | 194.6x | 126226 | 0.29% | 2904 | 4.796 |
| catalog_fetch | 36205942 | 1.21% | 75773 | 477.8x | 109228 | 0.30% | 6738 | 3.499 |
| pty | 36042966 | 1.21% | 387979 | 92.9x | 109228 | 0.30% | 7533 | 2.759 |
| provider_gemini | 35472055 | 1.19% | 100890 | 351.6x | 132090 | 0.37% | 7134 | 3.004 |
| runner_routing | 35027183 | 1.17% | 581233 | 60.3x | 127426 | 0.36% | 9159 | 4.127 |
| provider_responses | 34582562 | 1.16% | 173358 | 199.5x | 126202 | 0.36% | 7281 | 4.264 |
| mcp | 30817972 | 1.03% | 273594 | 112.6x | 109228 | 0.35% | 6051 | 4.102 |
| provider_bedrock | 30650096 | 1.03% | 240464 | 127.5x | 129918 | 0.42% | 6249 | 3.2 |

Full 274-row data: docs/per_crate_sa_census_76794.json (same directory).
Implication for 99s path: SA -3x cannot come from deepcopy defs (0.68%); volume is import-closure duplication across bare crates plus frontend expansion (sa/src 60-618x in top20). Whole-program/unit SA after assemble_units dedup is the number to cut; per-crate bare ranking identifies closure-heavy crates (tui_app first).

# Both differential runners require the exact named set of independent flags.
mode_defines() {
    local -a parts
    IFS=- read -ra parts <<< "$1"
    local scheduler="${parts[0]}" destination=0 defer=0 stable=0 heads=0 budget=0 feature
    case "$scheduler" in 0|1|2|3|4) ;; *) echo "Unknown scheduler: $scheduler" >&2; return 1;; esac
    for feature in "${parts[@]:1}"; do
        case "$feature" in
            dest) destination=1 ;;
            defer) defer=1 ;;
            stable) stable=1 ;;
            single) stable=2 ;;
            heads) heads=1 ;;
            budgetscan) budget=-1 ;;
            budget1|budget5|budget10|budget20|budget40|budget45|budget50|budget80|budget99|budget100) budget=${feature#budget} ;;
            *) echo "Unknown scheduler option: $feature" >&2; return 1 ;;
        esac
    done
    defines=(-DRZ_HEAP_SCHEDULER="$scheduler" -DRZ_HEAP_DESTINATION="$destination"
             -DRZ_HEAP_DEFER_BLOCKS="$defer" -DRZ_HEAP_STABLE_TAIL="$stable"
             -DRZ_HEAP_CHANNEL_HEADS="$heads" -DRZ_HEAP_SCAN_BUDGET="$budget")
    expected_config="$scheduler $destination $defer $stable $heads $budget"
}

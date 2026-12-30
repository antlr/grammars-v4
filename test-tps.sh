#!/usr/bin/bash
# No arguments: measure every configured target and rebuild both reports.
# Target arguments: measure only those targets and merge their columns.
#set -x

date

myrealpath ()                                                                                                                                                                                   
{                                                                                                                                                                                             
    f=$@;                                                                                                                                                                                     
    if [ -d "$f" ]; then                                                                                                                                                                      
        base="";                                                                                                                                                                              
        dir="$f";                                                                                                                                                                             
    else                                                                                                                                                                                      
        base="/$(basename "$f")";                                                                                                                                                             
        dir=$(dirname "$f");                                                                                                                                                                  
    fi;                                                                                                                                                                                       
    dir=$(cd "$dir" && /bin/pwd);                                                                                                                                                             
    echo "$dir$base"                                                                                                                                                                          
}

# true or false
quiet=true

# Number of times to run app per grammar for statistical averaging
N=3
tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT

# Get full path of this script.
full_path_script=$(myrealpath $0)
full_path_templates=$(dirname $full_path_script)/templates

# Sanity checks for required environment.
unameOut="$(uname -s)"
case "${unameOut}" in
    Linux*)     machine=Linux;;
    Darwin*)    machine=Mac;;
    CYGWIN*)    machine=Cygwin;;
    MINGW*|MSYS*) machine=MinGw;;
    *)          machine="UNKNOWN:${unameOut}"
esac
if [[ "$machine" != "Linux" && "$machine" != "Mac" && "$machine" != "MinGw" ]]
then
    echo "This script runs only in a Linux environment. Skipping."
    exit 0
fi

thetime()
{
    local hh
    local DIFF
    DIFF=$1
    hh="$(($DIFF / 3600 ))"
    mm="$((($DIFF % 3600) / 60))"
    ss="$(($DIFF % 60))"
    printf "%02d:%02d:%02d" $hh $mm $ss
}

# Compute mean ± SEM from a list of values (skipping "n.a." entries).
# Usage: compute_stats val1 val2 val3 ...
compute_stats() {
    printf '%s\n' "$@" | awk '
    {
        if ($1 != "n.a." && $1 != "") {
            count++; sum += $1; v[count] = $1
        }
    }
    END {
        if (count == 0) { print "n.a. ± n.a."; exit }
        mean = sum / count
        if (count == 1) { printf "%.4g ± n.a.\n", mean; exit }
        ss = 0
        for (i = 1; i <= count; i++) ss += (v[i] - mean)^2
        sem = sqrt(ss / (count * (count - 1)))
        printf "%.4g ± %.4g\n", mean, sem
    }'
}

function getopts-extra () {
    OPTARG=()
    declare i=0
    # if the next argument is not an option, then append it to array OPTARG
    while [[ ${OPTIND} -le $# && ${!OPTIND:0:1} != '-' ]]; do
        OPTARG[i]=${!OPTIND}
        let i++ OPTIND++
    done
}

# filter="all" or "diff" or "agnostic"
filter="all"
# order="grammar" or "target"
order="grammar"
failed=()
succeeded=()
skipped=""
grammars=()
targets=()
tests=()
table_time_rows=()
table_rate_rows=()

# Get "root" of the repo clone.
cwd=`pwd`
prefix=`pwd`
pushd $prefix > /dev/null 2>&1
while true
do
    if [ -f `pwd`/_scripts/test.sh ]
    then
        break
    elif [ `pwd` == "/" ]
    then
        break
    fi
    cd ..
done
if [ ! -f `pwd`/_scripts/test.sh ]
then
    echo "Not in repo."
    exit 1
fi
prefix=`pwd`
popd > /dev/null 2>&1

# Recompute grammar metadata in existing reports without rerunning benchmarks.
if [[ "${1:-}" == --left-factorable-only ]]; then
    values="$tmpdir/left-factorable.tsv"
    python3 -B "$prefix/scan_left_factorable.py" --output "$values" || exit 1
    current_commit=$(git -C "$prefix" rev-parse HEAD) || exit 1
    python3 "$prefix/update_perf_tables.py" factorable --values "$values" --head "$current_commit" || exit 1
    python3 "$prefix/md_to_sortable_html.py" "$prefix/perf1.md" || exit 1
    python3 "$prefix/md_to_sortable_html.py" "$prefix/perf2.md" || exit 1
    exit 0
fi

# Named targets update only their own columns in the existing reports.
if (( $# > 0 )); then
    declare -A selected=()
    selected_targets=()
    for requested in "$@"; do
        if [[ ! "$requested" =~ ^[A-Za-z][A-Za-z0-9]*$ ]]; then
            echo "Invalid target name: $requested" >&2
            exit 2
        fi
        if [[ ! -v selected[$requested] ]]; then
            selected[$requested]=1
            selected_targets+=("$requested")
        fi
    done
    report_rows="$tmpdir/report-rows.tsv"
    if ! python3 "$prefix/update_perf_tables.py" list > "$report_rows"; then
        exit 1
    fi
    IFS=$'\t' read -r marker report_commit < "$report_rows"
    current_commit=$(git -C "$prefix" rev-parse HEAD) || exit 1
    if [[ "$report_commit" != "$current_commit" ]]; then
        echo "Checking report commit $report_commit against $current_commit..."
        corpus_paths=(':(glob)**/*.g4' ':(glob)**/*.g4x' ':(glob)**/desc.xml' ':(glob)**/examples/**' ':(glob)**/.trgen-ignore')
        if git -C "$prefix" cat-file -e "$report_commit^{commit}" 2>/dev/null; then
            if ! git -C "$prefix" diff --quiet "$report_commit" "$current_commit" -- "${corpus_paths[@]}"; then
                echo "Grammar inputs changed since report commit $report_commit; run the full benchmark first." >&2
                exit 1
            fi
        else
            echo "Report commit $report_commit is unavailable in this clone; verifying the input count for each grammar." >&2
        fi
        if ! git -C "$prefix" diff --quiet HEAD -- "${corpus_paths[@]}"; then
            echo "Grammar inputs have uncommitted changes; run the full benchmark first." >&2
            exit 1
        fi
        if [[ -n "$(git -C "$prefix" ls-files --others --exclude-standard -- "${corpus_paths[@]}")" ]]; then
            echo "Grammar inputs include untracked files; run the full benchmark first." >&2
            exit 1
        fi
        echo "Reusing corpus from $report_commit; new target measurements use $current_commit." >&2
    fi
    values="$tmpdir/target-values.tsv"
    : > "$values"
    while IFS=$'\t' read -r grammar expected_count; do
        [[ "$grammar" == COMMIT ]] && continue
        grammar_dir="$prefix/$grammar"
        [[ -f "$grammar_dir/desc.xml" ]] || { echo "Missing grammar: $grammar" >&2; exit 1; }
        desc_targets=$(sed -n 's:.*<targets>\(.*\)</targets>.*:\1:p' "$grammar_dir/desc.xml" | head -1)
        desc_targets="${desc_targets//;/ }"
        desc_targets="${desc_targets//,/ }"
        for target in "${selected_targets[@]}"; do
            enabled=false
            for entry in $desc_targets; do
                [[ "$entry" == '*' || "$entry" == '+all' || "$entry" == "$target" ]] && enabled=true
                [[ "$entry" == "-$target" ]] && enabled=false
            done
            if [[ "$enabled" != true ]]; then
                printf '%s\t%s\tn.a.\tn.a.\n' "$grammar" "$target" >> "$values"
                continue
            fi
            log="$tmpdir/$(echo "$grammar" | tr '/' '_')-$target.log"
            generated_dir="$grammar_dir/Generated-$target"
            echo "=== $grammar $target: generating $generated_dir ==="
            if ! (cd "$grammar_dir" && dotnet trash gen -t "$target") > "$log" 2>&1 ||
               [[ ! -f "$generated_dir/build.sh" ]]; then
                echo "$target build failed for $grammar:" >&2
                tail -30 "$log" >&2
                printf '%s\t%s\tn.a.\tn.a.\n' "$grammar" "$target" >> "$values"
                continue
            fi
            echo "=== $grammar $target: building $generated_dir ==="
            if ! (cd "$generated_dir" && bash build.sh) >> "$log" 2>&1; then
                echo "$target build failed for $grammar:" >&2
                tail -30 "$log" >&2
                printf '%s\t%s\tn.a.\tn.a.\n' "$grammar" "$target" >> "$values"
                continue
            fi
            trash() { (cd "$grammar_dir" && dotnet trash "$@"); }
            cmd=$(grep '^files2=' "$generated_dir/test.sh" | head -1)
            [[ -n "$cmd" ]] || { echo "No input glob in $generated_dir/test.sh" >&2; exit 1; }
            files2=$(cd "$generated_dir" && eval "$cmd"; printf '%s' "$files2")
            inputs=()
            for f in $files2; do
                [[ -f "$grammar_dir/$f" ]] || continue
                if command -v cygpath >/dev/null 2>&1; then
                    inputs+=("$(cygpath -m "$grammar_dir/$f")")
                else
                    inputs+=("$grammar_dir/$f")
                fi
            done
            if [[ "${#inputs[@]}" != "$expected_count" ]]; then
                echo "$grammar $target: target corpus has ${#inputs[@]} files; report uses $expected_count. Recording n.a. so unlike corpora are not compared." >&2
                printf '%s\t%s\tn.a.\tn.a.\n' "$grammar" "$target" >> "$values"
                continue
            fi
            tt_values=(); pr_values=()
            if ! printf '%s\n' "${inputs[@]}" | (cd "$generated_dir" && bash run.sh -x) > "$log" 2>&1; then
                echo "$target warm-up failed for $grammar; see $log" >&2
            else
                for ((run=1; run<=N; run++)); do
                    echo "=== $grammar $target run $run/$N ==="
                    runlog="$tmpdir/$(echo "$grammar" | tr '/' '_')-$target-$run.log"
                    if ! printf '%s\n' "${inputs[@]}" | (cd "$generated_dir" && bash run.sh -x --perf) > "$runlog" 2>&1; then
                        tail -30 "$runlog" >&2
                        break
                    fi
                    tt=$(awk '/^TT:/{print $NF}' "$runlog" | tail -1)
                    pr=$(awk '/^PR:/{print $NF}' "$runlog" | tail -1)
                    if [[ -z "$tt" || -z "$pr" ]]; then
                        echo "Missing TT or PR in $grammar $target run $run:" >&2
                        tail -30 "$runlog" >&2
                        break
                    fi
                    grep -E '^(PT|OT|TT|PR):' "$runlog" || true
                    tt_values+=("$tt"); pr_values+=("$pr")
                done
            fi
            if (( ${#tt_values[@]} == N && ${#pr_values[@]} == N )); then
                tt_stat=$(compute_stats "${tt_values[@]}")
                pr_stat=$(compute_stats "${pr_values[@]}")
                echo "=== $grammar $target mean ± SEM: TT $tt_stat s; PR $pr_stat t/s ==="
                printf '%s\t%s\t%s\t%s\n' "$grammar" "$target" "$tt_stat" "$pr_stat" >> "$values"
            else
                echo "$target parse failed for $grammar; TT and PR are n.a." >&2
                printf '%s\t%s\tn.a.\tn.a.\n' "$grammar" "$target" >> "$values"
            fi
        done
    done < "$report_rows"
    python3 "$prefix/update_perf_tables.py" merge "${selected_targets[@]}" --values "$values" --head "$current_commit" || exit 1
    python3 "$prefix/md_to_sortable_html.py" "$prefix/perf1.md" || exit 1
    python3 "$prefix/md_to_sortable_html.py" "$prefix/perf2.md" || exit 1
    exit 0
fi

rm -rf `find . -name 'Generated*' -type d`

# Pre-process long options not handled by getopts.
antlr_version=""

if [ "${#grammars[@]}" -gt 0 ]
then
    : # grammars explicitly specified via -g; skip discovery
elif [ "$filter" == "all" ]
then
    grammars=()
    # Test grammars for the enclosing directories.
    directories=`find . -name desc.xml | grep -v Generated | grep -v examples | sed 's#/desc.xml##' | sort -u`
    for g in $directories
    do
        pushd $g > /dev/null 2>&1
        g=`pwd`
        g=${g##*$prefix/}
        popd > /dev/null 2>&1
        grammars+=( $g )
    done
    grammars=( $(for g in "${grammars[@]}"; do echo "${g}"; done | sort -u) )
fi

grammars=($(echo "${grammars[@]}" | tr ' ' '\n' | sort -u | tr '\n' ' '))

if [ "${#grammars[@]}" -eq 0 ]
then
    echo There are no grammars in current directory to test.
    exit 0
fi

targets=( CSharp )

# Compute cross product
for g in ${grammars[@]}
do
    for t in ${targets[@]}
    do
        tests+=( "$g,$t" )
    done
done

# Sort the list of <grammar, target> tuples if needed.
if [[ "$order" == "grammars" ]]; then sorted="1"; else sorted="2"; fi
#tests=`echo $tests | fmt -w 1 | sort -t ',' -k "$sorted"`

# Perform tests in order.
for test in ${tests[@]}
do
    all=( $(echo $test | tr "," "\n") )
    testname=`echo ${all[0]} | tr -d '\n' | tr -d ' '`
    target=${all[1]}
    if [ ! -d "$prefix/$testname" ]
    then
        echo not there.
        exit 1
    fi
    pushd "$prefix/$testname" > /dev/null

    if [ ! -f desc.xml ]
    then
        popd > /dev/null
        continue
    fi
    desc_targets=`dotnet trash xml2 desc.xml | grep '/desc/targets'`
    if [ "${PIPESTATUS[0]}" -ne 0 ]
    then
        echo "The desc.xml for $testname is malformed. Skipping."
        popd > /dev/null
        continue
    fi
    desc_targets="${desc_targets##*=}"
    desc_targets=`echo "$desc_targets" | tr ',' ' ' | tr ';' ' '`

    read -r -a desc_target_list <<< "$desc_targets"
    target_enabled() {
        local requested=$1 entry enabled=false
        for entry in "${desc_target_list[@]}"; do
            if [[ "$entry" == "+all" || "$entry" == "*" ]]; then enabled=true; fi
            if [[ "$entry" == "-$requested" ]]; then enabled=false; fi
            if [[ "$entry" == "$requested" ]]; then enabled=true; fi
        done
        [[ "$enabled" == true ]]
    }
    if ! target_enabled "$target"
    then
        popd > /dev/null
        continue
    fi

    # Generate driver source code.

    if [ $quiet != "true" ]; then echo "Generating driver for $testname."; fi
    trgen_opts=(-t "$target")
    [[ -n "$antlr_version" ]] && trgen_opts+=(--antlr-version "$antlr_version")
    trgen_log="$tmpdir/$(echo "$testname" | tr '/' '_')_trgen.txt"
    bad=$(dotnet trash gen "${trgen_opts[@]}" 2>"$trgen_log")
    for i in $bad; do failed+=( "$testname/$target" ); done

    for d in `echo Generated-$target`
    do
        if [ ! -d $d ]; then continue; fi
        if [ ! -f $d/build.sh ]; then echo " no build.sh"; continue; fi

        # Build driver code.
        if [ $quiet != "true" ]; then echo "Building."; fi
        pushd $d > /dev/null
        date1=$(date +"%s")
        bash build.sh > output.txt 2>&1
        status="$?"
        date2=$(date +"%s")
        DIFF=$(($date2-$date1))
        if [ "$status" != "0" ]
        then
            popd > /dev/null
            continue
        fi

        echo $testname
    
	generated_dir=$(pwd -P)
	trash() { (cd ".." && dotnet trash "$@"); }

        # Gather list of test inputs.
        cmd=`grep '^files2' test.sh`

        eval "$cmd"
	pushd .. > /dev/null
        files=()
        for f in $files2
        do
            if [ -d "$f" ]; then continue; fi
            files+=( $f )
        done
        if [ ${#files[@]} -eq 0 ]
        then
            popd > /dev/null
            popd > /dev/null
            continue
        fi
	popd > /dev/null
        test_file_count=${#files[@]}

        # Coverage is measured once per grammar, outside the timed runs.
        # test-cover.sh can exit successfully even when trcover fails, so
        # require a fresh report with its expected final line.
        coverage='n.a.'
        coverage_log="$tmpdir/$(echo "$testname" | tr '/' '_')_coverage.txt"
        rm -f cover.html
        if [[ -f test-cover.sh ]] && bash test-cover.sh > "$coverage_log" 2>&1 && [[ -f cover.html ]]; then
            coverage_value=$(tail -n 1 cover.html | tr -d '\r' |
                sed -nE 's/^Percent rules covered[[:space:]]+([0-9]+([.][0-9]+)?)$/\1/p')
            [[ -n "$coverage_value" ]] && coverage="${coverage_value}%"
        fi
        if [[ "$coverage" == 'n.a.' ]]; then
            echo "Coverage unavailable for $testname; see $coverage_log" >&2
        fi

	# Warmup run (discarded): lets Windows AV pre-scan the executable.
        printf '%s\n' "${files[@]}" | trash parse -p Generated-$target --no-output -x

        # Run app N times, tee raw output to stdout, capture for stats.
        run_pt=(); run_ot=(); run_tt=(); run_tps=(); run_warm_tps=(); run_speedup=()
        for ((run=1; run<=N; run++)); do
            echo "=== $testname run $run/$N ==="
            runfile="$tmpdir/$(echo "$testname" | tr '/' '_')_run${run}.txt"
            printf '%s\n' "${files[@]}" | trash parse -p Generated-$target --perf --no-output -x 2>&1 | tee "$runfile"
            run_pt+=(      "$(awk '/^PT:/{print $NF}'               "$runfile" | tail -1)" )
            run_ot+=(      "$(awk '/^OT:/{print $NF}'               "$runfile" | tail -1)" )
            run_tt+=(      "$(awk '/^TT:/{print $NF}'               "$runfile" | tail -1)" )
            run_tps+=(     "$(awk '/^(PR|TPS):/{print $NF}'         "$runfile" | tail -1)" )
            run_warm_tps+=("$(awk '/^Post-warmup (PR|TPS):/{print $NF}' "$runfile" | tail -1)" )
            run_speedup+=( "$(awk '/^Post-warmup speed up:/{print $NF}' "$runfile" | tail -1)" )
        done
        pt_stat=$(      compute_stats "${run_pt[@]}")
        ot_stat=$(      compute_stats "${run_ot[@]}")
        tt_stat=$(      compute_stats "${run_tt[@]}")
        tps_stat=$(     compute_stats "${run_tps[@]}")
        warm_tps_stat=$(compute_stats "${run_warm_tps[@]}")
        speedup_stat=$( compute_stats "${run_speedup[@]}")


	
        # Profile separately so ambiguity tracking does not affect parse timings.
        ambiguity_file="$tmpdir/$(echo "$testname" | tr '/' '_')_ambiguities.txt"

	printf '%s\n' "${files[@]}" | trash perf -p Generated-$target -x -c a > "$ambiguity_file" 2> /dev/null
	cp "$ambiguity_file" ./asdfasdfasdf
        ambiguity_count=$(awk 'NF == 1 && $1 ~ /^[0-9]+$/ { sum += $1 } END { print sum+0 }' "$ambiguity_file")

        left_factorable='n.a.'
        left_factor_log="$tmpdir/$(echo "$testname" | tr '/' '_')_left_factorable.log"
        if left_factorable=$(bash "$prefix/check-left-factorable.sh" "$prefix/$testname" "$prefix/factor-common-ends.xq" 2> "$left_factor_log"); then
            echo "$testname: Left-Factorable $left_factorable"
        else
            echo "Left-factorability check failed for $testname; see $left_factor_log" >&2
            left_factorable='n.a.'
        fi

        # Count target-language blocks in every lexer, parser, and combined grammar.
        action_counts=$(dotnet trash parse -t ANTLRv4 ../*.g4 2> /dev/null |
            dotnet trash xpath '//actionBlock | //argActionBlock' |
            dotnet trash text --text -c)
        action_count=$(printf '%s\n' "$action_counts" |
            awk -F: 'NF > 1 && $NF ~ /^[0-9]+$/ { sum += $NF } END { print sum+0 }')

        # The interpreted parser cannot run target-language actions or a
        # custom parser/lexer superclass. Build the tables once, outside the
        # timed runs, and keep them in a temporary directory for all N runs.
        ttt_stat='n.a.'
        prt_stat='n.a.'
        action_free=true
        if (( action_count > 0 )) || grep -Eq 'superClass[[:space:]]*=' ../*.g4; then
            action_free=false
        fi
        if [[ "$action_free" == true ]]; then
            interp_dir="$tmpdir/$(echo "$testname" | tr '/' '_')_interp"
            mkdir -p "$interp_dir"
            interp_log="$tmpdir/$(echo "$testname" | tr '/' '_')_interp.txt"
            if (set -o pipefail; cd .. && dotnet trash parse -t ANTLRv4 ./*.g4 |
                dotnet trash interp -o "$interp_dir") > "$interp_log" 2>&1; then
                if printf '%s\n' "${files[@]}" |
                    trash parse --allstar -L "$interp_dir" --no-output -x > /dev/null 2>&1; then
                    run_ttt=()
                    run_prt=()
                    allstar_ok=true
                    for ((run=1; run<=N; run++)); do
                        echo "=== $testname AllStar run $run/$N ==="
                        runfile="$tmpdir/$(echo "$testname" | tr '/' '_')_allstar_run${run}.txt"
                        printf '%s\n' "${files[@]}" |
                            trash parse --allstar -L "$interp_dir" --perf --no-output -x 2>&1 |
                            tee "$runfile"
                        parse_status=${PIPESTATUS[1]}
                        run_time=$(awk '/^TT:/{print $NF}' "$runfile" | tail -1)
                        run_rate=$(awk '/^(PR|TPS):/{print $NF}' "$runfile" | tail -1)
                        if (( parse_status != 0 )) || [[ -z "$run_time" || -z "$run_rate" ]]; then
                            allstar_ok=false
                            break
                        fi
                        run_ttt+=("$run_time")
                        run_prt+=("$run_rate")
                    done
                    if [[ "$allstar_ok" == true ]]; then
                        ttt_stat=$(compute_stats "${run_ttt[@]}")
                        prt_stat=$(compute_stats "${run_prt[@]}")
                    fi
                else
                    echo "AllStar warm-up failed for $testname; TT* is n.a." >&2
                fi
            else
                echo "AllStar table generation failed for $testname; TT* is n.a. See $interp_log" >&2
            fi
        fi

        # OphiRust can only run grammars without target-language actions or
        # custom superclasses. Its input paths are relative to Generated-OphiRust.
        ttr_stat='n.a.'
        prr_stat='n.a.'
        if [[ "$action_free" == true ]]; then
            rust_log="$tmpdir/$(echo "$testname" | tr '/' '_')_ophirust_build.txt"
            if (cd .. && dotnet trash gen -t OphiRust --force) > "$rust_log" 2>&1 &&
                (cd ../Generated-OphiRust && bash build.sh) >> "$rust_log" 2>&1; then
                rust_exe=./target/release/test
                [[ "$machine" == MinGw ]] && rust_exe+=.exe
                if printf '../%s\n' "${files[@]}" |
                    (cd ../Generated-OphiRust && "$rust_exe" -x) > /dev/null 2>&1; then
                    run_ttr=()
                    run_prr=()
                    rust_ok=true
                    for ((run=1; run<=N; run++)); do
                        echo "=== $testname OphiRust run $run/$N ==="
                        runfile="$tmpdir/$(echo "$testname" | tr '/' '_')_ophirust_run${run}.txt"
                        printf '../%s\n' "${files[@]}" |
                            (cd ../Generated-OphiRust && "$rust_exe" -x --perf) 2>&1 |
                            tee "$runfile"
                        parse_status=${PIPESTATUS[1]}
                        run_time=$(awk '/^TT:/{print $NF}' "$runfile" | tail -1)
                        run_rate=$(awk '/^PR:/{print $NF}' "$runfile" | tail -1)
                        if (( parse_status != 0 )) || [[ -z "$run_time" || -z "$run_rate" ]]; then
                            rust_ok=false
                            break
                        fi
                        run_ttr+=("$run_time")
                        run_prr+=("$run_rate")
                    done
                    if [[ "$rust_ok" == true ]]; then
                        ttr_stat=$(compute_stats "${run_ttr[@]}")
                        prr_stat=$(compute_stats "${run_prr[@]}")
                    else
                        echo "OphiRust parse failed for $testname; TTR and PRR are n.a." >&2
                    fi
                else
                    echo "OphiRust warm-up failed for $testname; TTR and PRR are n.a." >&2
                fi
            else
                echo "OphiRust build failed for $testname; TTR and PRR are n.a. See $rust_log" >&2
            fi
        fi

        # Galop also requires action-free grammars. Generate and build once,
        # then discard one warm-up run before measuring the same input corpus.
        ttgalop_stat='n.a.'
        prgalop_stat='n.a.'
        if [[ "$action_free" == true ]]; then
            galop_log="$tmpdir/$(echo "$testname" | tr '/' '_')_galop_build.txt"
            if (cd .. && dotnet trash gen -t Galop --force \
                --template-sources-directory "$prefix/_scripts/templates") > "$galop_log" 2>&1 &&
                (cd ../Generated-Galop && bash build.sh) >> "$galop_log" 2>&1; then
                if printf '../%s\n' "${files[@]}" |
                    (cd ../Generated-Galop && bash run.sh -x -q) > /dev/null 2>&1; then
                    run_galop_tt=()
                    run_galop_pr=()
                    galop_ok=true
                    for ((run=1; run<=N; run++)); do
                        echo "=== $testname Galop run $run/$N ==="
                        runfile="$tmpdir/$(echo "$testname" | tr '/' '_')_galop_run${run}.txt"
                        printf '../%s\n' "${files[@]}" |
                            (cd ../Generated-Galop && bash run.sh -x --perf) 2>&1 |
                            tee "$runfile"
                        parse_status=${PIPESTATUS[1]}
                        run_time=$(awk '/^TT:/{print $NF}' "$runfile" | tail -1)
                        run_rate=$(awk '/^PR:/{print $NF}' "$runfile" | tail -1)
                        if (( parse_status != 0 )) || [[ -z "$run_time" || -z "$run_rate" ]]; then
                            galop_ok=false
                            break
                        fi
                        run_galop_tt+=("$run_time")
                        run_galop_pr+=("$run_rate")
                    done
                    if [[ "$galop_ok" == true ]]; then
                        ttgalop_stat=$(compute_stats "${run_galop_tt[@]}")
                        prgalop_stat=$(compute_stats "${run_galop_pr[@]}")
                    else
                        echo "Galop parse failed for $testname; TTGalop and PRGalop are n.a." >&2
                    fi
                else
                    echo "Galop warm-up failed for $testname; TTGalop and PRGalop are n.a." >&2
                fi
            else
                echo "Galop build failed for $testname; TTGalop and PRGalop are n.a. See $galop_log" >&2
            fi
        fi

        # Measure the other generated targets on the same inputs. Each target
        # gets its own build and one discarded warm-up before the timed runs.
        ttj_stat='n.a.'; prj_stat='n.a.'
        ttd_stat='n.a.'; prd_stat='n.a.'
        ttg_stat='n.a.'; prg_stat='n.a.'
        ttantlr4ng_stat='n.a.'; prantlr4ng_stat='n.a.'
        for extra_target in Java Dart Go Antlr4ng; do
            # Antlr4ng is measured only when desc.xml declares support.
            if [[ "$extra_target" == Antlr4ng ]] && ! target_enabled Antlr4ng; then
                continue
            fi
            extra_gen_opts=(-t "$extra_target")
            [[ "$extra_target" != Antlr4ng ]] && extra_gen_opts+=(--force)
            extra_log="$tmpdir/$(echo "$testname" | tr '/' '_')_${extra_target}_build.txt"
            if ! (cd .. && dotnet trash gen "${extra_gen_opts[@]}") > "$extra_log" 2>&1 ||
               ! (cd "../Generated-$extra_target" && bash build.sh) >> "$extra_log" 2>&1; then
                echo "$extra_target build failed for $testname; TT and PR are n.a. See $extra_log" >&2
                continue
            fi
            if ! printf '../%s\n' "${files[@]}" |
                (cd "../Generated-$extra_target" && bash run.sh -x) > /dev/null 2>&1; then
                echo "$extra_target warm-up failed for $testname; TT and PR are n.a." >&2
                continue
            fi

            run_extra_tt=()
            run_extra_pr=()
            extra_ok=true
            for ((run=1; run<=N; run++)); do
                echo "=== $testname $extra_target run $run/$N ==="
                runfile="$tmpdir/$(echo "$testname" | tr '/' '_')_${extra_target}_run${run}.txt"
                printf '../%s\n' "${files[@]}" |
                    (cd "../Generated-$extra_target" && bash run.sh -x --perf) 2>&1 |
                    tee "$runfile"
                parse_status=${PIPESTATUS[1]}
                run_time=$(awk '/^TT:/{print $NF}' "$runfile" | tail -1)
                run_rate=$(awk '/^PR:/{print $NF}' "$runfile" | tail -1)
                if (( parse_status != 0 )) || [[ -z "$run_time" || -z "$run_rate" ]]; then
                    extra_ok=false
                    break
                fi
                run_extra_tt+=("$run_time")
                run_extra_pr+=("$run_rate")
            done
            if [[ "$extra_ok" == true ]]; then
                extra_tt_stat=$(compute_stats "${run_extra_tt[@]}")
                extra_pr_stat=$(compute_stats "${run_extra_pr[@]}")
                case "$extra_target" in
                    Java) ttj_stat=$extra_tt_stat; prj_stat=$extra_pr_stat ;;
                    Dart) ttd_stat=$extra_tt_stat; prd_stat=$extra_pr_stat ;;
                    Go)   ttg_stat=$extra_tt_stat; prg_stat=$extra_pr_stat ;;
                    Antlr4ng) ttantlr4ng_stat=$extra_tt_stat; prantlr4ng_stat=$extra_pr_stat ;;
                esac
            else
                echo "$extra_target parse failed for $testname; TT and PR are n.a." >&2
            fi
        done

        # Match the top-level parser selected by trgen to its source .g4.
        # A combined grammar named Foo produces the top-level FooParser.
        combined=no
        top_level_names=$(sed -n 's/^Top-level grammars //p' "$trgen_log" |
            tr -d '\r' | tr '\n' ' ')
        combined_xpath='//grammarSpec[not(grammarDecl/grammarType/LEXER or grammarDecl/grammarType/PARSER) and not(prequelConstruct/optionsSpec/option[identifier/text() = "tokenVocab"])]'
        for grammar_file in ../*.g4; do
            [[ -f "$grammar_file" ]] || continue
            grammar_name=${grammar_file##*/}
            grammar_name=${grammar_name%.g4}
            [[ " $top_level_names " == *" ${grammar_name}Parser "* ]] || continue
            combined_count=$(dotnet trash parse -t ANTLRv4 "$grammar_file" 2>/dev/null |
                MSYS2_ARG_CONV_EXCL='//' dotnet trash xpath "$combined_xpath" |
                dotnet trash text --text -c 2>/dev/null)
            if [[ "$combined_count" == 1 ]]; then
                combined=yes
                break
            fi
        done

        row_number=$((${#table_time_rows[@]} + 1))
        table_time_rows+=("| ${row_number} | ${testname} | ${combined} | ${test_file_count} | ${coverage} | ${action_count} | ${ambiguity_count} | ${left_factorable} | ${tt_stat} | ${ttt_stat} | ${ttr_stat} | ${ttj_stat} | ${ttd_stat} | ${ttg_stat} | ${ttgalop_stat} | ${ttantlr4ng_stat} |")
        table_rate_rows+=("| ${row_number} | ${testname} | ${combined} | ${test_file_count} | ${coverage} | ${action_count} | ${ambiguity_count} | ${left_factorable} | ${tps_stat} | ${prt_stat} | ${prr_stat} | ${prj_stat} | ${prd_stat} | ${prg_stat} | ${prgalop_stat} | ${prantlr4ng_stat} |")
        popd > /dev/null
    done
    popd > /dev/null
done

# Write both Markdown reports and render their sortable HTML counterparts.
if [ ${#table_time_rows[@]} -gt 0 ]; then
    git_commit=$(git -C "$prefix" rev-parse HEAD 2>/dev/null) || git_commit="unknown"
    git_tags="none"
    if [[ "$git_commit" != "unknown" ]]; then
        tags_at_commit=$(git -C "$prefix" tag --points-at "$git_commit" 2>/dev/null |
            awk 'NF { printf "%s%s", separator, $0; separator=", " }')
        [[ -n "$tags_at_commit" ]] && git_tags="$tags_at_commit"
    fi
    machine_info=$(dotnet trash machine)

    write_common_header() {
        local metric=$1
        printf '## Performance Summary: %s (N=%s runs, mean \u00b1 SEM)\n\n' "$metric" "$N"
        printf 'Git commit: `%s`\n\nGit tag: `%s`\n\n' "$git_commit" "$git_tags"
        printf '%s\n\n' "$machine_info"
        cat <<'EOF'

### Column key

| Label | Description |
|---|---|
| `Number` | Current row position in the Results table |
| `Grammar Name` | Grammar directory in grammars-v4 |
| `Combined` | `yes` if the top-level grammar is combined and has no `tokenVocab` option; otherwise `no` |
| `Test files` | Number of inputs in the selected `files` array |
| `Coverage` | Percentage of parser rules covered by the C# test corpus according to `test-cover.sh`; `n.a.` if no report was produced |
| `Actions` | Number of grammar action and argument-action blocks |
| `Ambiguities` | Ambiguities found by the separate C# profiling run |
| `Left-Factorable` | `yes` if `factor-common-ends.xq` changes at least one .g4 file in the grammar directory; `no` if none changes; `n.a.` if the check fails |
EOF
    }

    {
        write_common_header 'Total time'
        cat <<'EOF'
| `TTCSharp` | **Total time, native C#** — overall wall-clock time for the generated C# parser run |
| `TTAllStar` | **Total time, table-driven interpreter** — overall wall-clock time for `dotnet trash parse --allstar`; `n.a.` when the grammar requires target-language actions or a custom superclass |
| `TTOphiRust` | **Total time, OphiRust** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |
| `TTJava` | **Total time, Java** — `n.a.` when generation, build, or parse fails |
| `TTDart` | **Total time, Dart** — `n.a.` when generation, build, or parse fails |
| `TTGo` | **Total time, Go** — `n.a.` when generation, build, or parse fails |
| `TTGalop` | **Total time, Galop** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |
| `TTAntlr4ng` | **Total time, Antlr4ng** — `n.a.` when the target is absent from `desc.xml`, or generation, build, or parse fails |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | Left-Factorable | TTCSharp (s) | TTAllStar (s) | TTOphiRust (s) | TTJava (s) | TTDart (s) | TTGo (s) | TTGalop (s) | TTAntlr4ng (s) |
|---|---|---|---:|---:|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|
EOF
        printf '%s\n' "${table_time_rows[@]}"
    } > "$prefix/perf1.md"

    {
        write_common_header 'Parse rate'
        cat <<'EOF'
| `PRCSharp` | **Parse rate, native C#** — `total tokens / PT` for the generated C# parser |
| `PRAllStar` | **Parse rate, table-driven interpreter** — `total tokens / PT` for `dotnet trash parse --allstar`; `n.a.` when `TTAllStar` is unavailable |
| `PROphiRust` | **Parse rate, OphiRust** — `n.a.` when `TTOphiRust` is unavailable |
| `PRJava` | **Parse rate, Java** — `n.a.` when generation, build, or parse fails |
| `PRDart` | **Parse rate, Dart** — `n.a.` when generation, build, or parse fails |
| `PRGo` | **Parse rate, Go** — `n.a.` when generation, build, or parse fails |
| `PRGalop` | **Parse rate, Galop** — `n.a.` when `TTGalop` is unavailable |
| `PRAntlr4ng` | **Parse rate, Antlr4ng** — `n.a.` when `TTAntlr4ng` is unavailable |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | Left-Factorable | PRCSharp (t/s) | PRAllStar (t/s) | PROphiRust (t/s) | PRJava (t/s) | PRDart (t/s) | PRGo (t/s) | PRGalop (t/s) | PRAntlr4ng (t/s) |
|---|---|---|---:|---:|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|
EOF
        printf '%s\n' "${table_rate_rows[@]}"
    } > "$prefix/perf2.md"

    if ! python3 "$prefix/md_to_sortable_html.py" "$prefix/perf1.md"; then
        failed+=( "perf1.html" )
    fi
    if ! python3 "$prefix/md_to_sortable_html.py" "$prefix/perf2.md"; then
        failed+=( "perf2.html" )
    fi
fi

date

myrealpath ()                                                                                                                                                                                   

if [[ "$failed" == "" ]]
then
    exit 0
else
    exit 1
fi

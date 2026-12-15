#!/usr/bin/bash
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
    MINGW*)     machine=MinGw;;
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

    yes=false;
    for t in $desc_targets
    do
        if [ "$t" == "+all" ]; then yes=true; fi
        if [ "$t" == "-$target" ]; then yes=false; fi
        if [ "$t" == "$target" ]; then yes=true; fi
    done
    if [ "$yes" == "false" ]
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
        for extra_target in Java Dart Go; do
            extra_log="$tmpdir/$(echo "$testname" | tr '/' '_')_${extra_target}_build.txt"
            if ! (cd .. && dotnet trash gen -t "$extra_target" --force) > "$extra_log" 2>&1 ||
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
        table_time_rows+=("| ${row_number} | ${testname} | ${combined} | ${test_file_count} | ${coverage} | ${action_count} | ${ambiguity_count} | ${tt_stat} | ${ttt_stat} | ${ttr_stat} | ${ttj_stat} | ${ttd_stat} | ${ttg_stat} | ${ttgalop_stat} |")
        table_rate_rows+=("| ${row_number} | ${testname} | ${combined} | ${test_file_count} | ${coverage} | ${action_count} | ${ambiguity_count} | ${tps_stat} | ${prt_stat} | ${prr_stat} | ${prj_stat} | ${prd_stat} | ${prg_stat} | ${prgalop_stat} |")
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
EOF
    }

    {
        write_common_header 'Total time'
        cat <<'EOF'
| `TTC` | **Total time, native C#** — overall wall-clock time for the generated C# parser run |
| `TT*` | **Total time, table-driven interpreter** — overall wall-clock time for `dotnet trash parse --allstar`; `n.a.` when the grammar requires target-language actions or a custom superclass |
| `TTR` | **Total time, OphiRust** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |
| `TTJ` | **Total time, Java** — `n.a.` when generation, build, or parse fails |
| `TTD` | **Total time, Dart** — `n.a.` when generation, build, or parse fails |
| `TTG` | **Total time, Go** — `n.a.` when generation, build, or parse fails |
| `TTGalop` | **Total time, Galop** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | TTC (s) | TT* (s) | TTR (s) | TTJ (s) | TTD (s) | TTG (s) | TTGalop (s) |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
EOF
        printf '%s\n' "${table_time_rows[@]}"
    } > "$prefix/perf1.md"

    {
        write_common_header 'Parse rate'
        cat <<'EOF'
| `PRC` | **Parse rate, native C#** — `total tokens / PT` for the generated C# parser |
| `PR*` | **Parse rate, table-driven interpreter** — `total tokens / PT` for `dotnet trash parse --allstar`; `n.a.` when `TT*` is unavailable |
| `PRR` | **Parse rate, OphiRust** — `n.a.` when `TTR` is unavailable |
| `PRJ` | **Parse rate, Java** — `n.a.` when generation, build, or parse fails |
| `PRD` | **Parse rate, Dart** — `n.a.` when generation, build, or parse fails |
| `PRG` | **Parse rate, Go** — `n.a.` when generation, build, or parse fails |
| `PRGalop` | **Parse rate, Galop** — `n.a.` when `TTGalop` is unavailable |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | PRC (t/s) | PR* (t/s) | PRR (t/s) | PRJ (t/s) | PRD (t/s) | PRG (t/s) | PRGalop (t/s) |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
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

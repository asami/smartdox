#!/usr/bin/env bash
# Generate Phase 17 evidence. Inspect the rendered pages and links separately.
# Usage: phase17-native-acceptance.sh matrix|consumer|consumer-matrix|diagnose-pdf JAVA SMARTDOX_CP_FILE COZY_CP_FILE INPUT_ROOT OUTPUT_ROOT [ARTICLE_RELATIVE_PATH]
# matrix: INPUT_ROOT contains the phase17 fixtures; consumer: INPUT_ROOT is an
# isolated site copy and ARTICLE_RELATIVE_PATH names its article .dox file.
set -euo pipefail

if [[ $# -lt 6 || $# -gt 7 ]]; then
  echo "usage: $0 matrix|consumer|consumer-matrix|diagnose-pdf JAVA SMARTDOX_CP_FILE COZY_CP_FILE INPUT_ROOT OUTPUT_ROOT [ARTICLE_RELATIVE_PATH]" >&2
  exit 2
fi
mode=$1 java=$2 smartcpfile=$3 cozycpfile=$4 input=$5 output=$6
article=${7:-}
[[ $java = /* && $smartcpfile = /* && $cozycpfile = /* && $input = /* && $output = /* ]] || { echo 'Paths must be absolute' >&2; exit 2; }
[[ -x $java && -s $smartcpfile && -s $cozycpfile && -d $input && ! -e $output ]] || { echo 'Missing input or output already exists' >&2; exit 2; }
smartcp=$(cat "$smartcpfile")
cozycp=$(cat "$cozycpfile")
mkdir -p "$output"

site() {
  local engine=$1 cp=$2 source=$3 destination=$4
  mkdir -p "$destination"
  (cd "$destination" && "$java" -cp "$cp" "$engine" site -strategy full -output.scope.policy all "$source") >"$destination/site.log" 2>&1
  find "$destination" -type f -name '*.html' -size +0c -print >"$destination/html-files.txt"
  [[ -s $destination/html-files.txt ]] || { echo "No HTML generated: $destination" >&2; exit 1; }
}

pdf() {
  local engine=$1 cp=$2 source=$3 destination=$4 locale=$5 latexengine=${6:-}
  local args=(pdf "$source" --renderer latex --dependency-mode docker --output "$destination")
  if [[ $locale != absent ]]; then args+=(--locale "$locale"); fi
  if [[ -n $latexengine ]]; then args+=(--latex-engine "$latexengine"); fi
  (cd "$output" && "$java" -cp "$cp" "$engine" "${args[@]}") >"$destination.log" 2>&1
  [[ -s $destination ]] || { echo "No PDF generated: $destination" >&2; exit 1; }
}


consumer() {
  local source=$1 destination=$2 relative=$3
  [[ -n $relative && $relative != /* && $relative != *..* && -f $source/$relative ]] || { echo 'consumer requires a relative article path in the isolated input' >&2; exit 2; }
  site cozy.Cozy "$cozycp" "$source" "$destination/site"
  local htmlname=${relative##*/}
  htmlname=${htmlname%.dox}.html
  find "$destination/site" -type f -name "$htmlname" -size +0c -print >"$destination/site/article-html-files.txt"
  [[ -s $destination/site/article-html-files.txt ]] || { echo "Missing article HTML: $source/$relative" >&2; exit 1; }
  mkdir -p "$destination/pdf"
  for locale in ja en; do
    pdf cozy.Cozy "$cozycp" "$source/$relative" "$destination/pdf/$locale.pdf" "$locale"
  done
}

case $mode in
  matrix)
    [[ -z $article ]] || { echo 'matrix takes no article path' >&2; exit 2; }
    for name in baseline insert delete reorder caption-only appendices no-appendix; do
      mkdir -p "$output/inputs/$name/guide"
      cp "$input/$name.dox" "$output/inputs/$name/guide/$name.dox"
      base64 --decode <"$input/pixel.png.base64" >"$output/inputs/$name/guide/pixel.png"
      site org.smartdox.service.SmartDoxService "$smartcp" "$output/inputs/$name" "$output/site/$name"
      for locale in ja en; do
        [[ -s "$output/site/$name/doxsite.d/$locale/guide/$name.html" ]] || { echo "Missing localized article: $name ($locale)" >&2; exit 1; }
      done
      mkdir -p "$output/pdf/$name"
      for locale in ja en; do
        pdf org.smartdox.service.SmartDoxService "$smartcp" "$output/inputs/$name/guide/$name.dox" "$output/pdf/$name/$locale.pdf" "$locale"
      done
    done
    for locale in ja en; do
      pdf org.smartdox.service.SmartDoxService "$smartcp" "$output/inputs/appendices/guide/appendices.dox" "$output/pdf/appendices/$locale-uplatex.pdf" "$locale" uplatex
    done
    pdf org.smartdox.service.SmartDoxService "$smartcp" "$output/inputs/caption-only/guide/caption-only.dox" "$output/pdf/caption-only/absent.pdf" absent
    # The error text is the contract; Java's top-level launcher may exit zero.
    (cd "$output" && "$java" -cp "$smartcp" org.smartdox.service.SmartDoxService pdf "$output/inputs/caption-only/guide/caption-only.dox" --renderer latex --locale INVALID --output "$output/invalid.pdf") >"$output/invalid-locale.log" 2>&1 || true
    rg -q 'pdf\.locale\.invalid' "$output/invalid-locale.log"
    (cd "$output" && "$java" -cp "$smartcp" org.smartdox.service.SmartDoxService pdf "$input/missing-reference.dox" --renderer latex --locale en --output "$output/missing.pdf") >"$output/missing-reference.log" 2>&1 || true
    rg -q 'document\.reference\.undefined' "$output/missing-reference.log"
    [[ ! -s $output/invalid.pdf && ! -s $output/missing.pdf ]]
    ;;
  consumer)
    consumer "$input" "$output" "$article"
    ;;
  consumer-matrix)
    [[ -z $article ]] || { echo 'consumer-matrix takes no article path' >&2; exit 2; }
    for name in knowledge-ja-baseline knowledge-ja-insert knowledge-ja-reorder \
      knowledge-en-baseline knowledge-en-insert knowledge-en-reorder \
      live-baseline live-reorder live-without-appendix; do
      consumer "$input/$name" "$output/$name" guide/fixture.dox
    done
    ;;
  diagnose-pdf)
    [[ -n $article && $article != /* && $article != *..* && -f $input/$article && -x /usr/local/bin/docker ]] || { echo 'diagnose-pdf requires a relative article and /usr/local/bin/docker' >&2; exit 2; }
    cat >"$output/docker-shim" <<'SHIM'
#!/usr/bin/env bash
exec /usr/local/bin/docker "$@" >>"$PHASE17_DOCKER_LOG" 2>&1
SHIM
    chmod +x "$output/docker-shim"
    (cd "$output" && PHASE17_DOCKER_LOG="$output/docker.log" "$java" -cp "$smartcp" org.smartdox.service.SmartDoxService pdf "$input/$article" --renderer latex --dependency-mode docker --locale ja --output "$output/diagnostic.pdf" --docker "$output/docker-shim") >"$output/pdf.log" 2>&1
    [[ -s $output/diagnostic.pdf ]] || { echo 'No diagnostic PDF generated' >&2; exit 1; }
    ;;
  *) echo "Unknown mode: $mode" >&2; exit 2 ;;
esac
printf 'Generated evidence in %s; page and link inspection remains required.\n' "$output"

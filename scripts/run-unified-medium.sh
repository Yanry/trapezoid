#!/usr/bin/env bash
set -euo pipefail
repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "${repo_root}"
# Fedora separates the recursive Verilator executable from its data root.
if [[ -x /usr/bin/verilator_bin && -d /usr/share/verilator/include ]]; then
  compat_root="${repo_root}/simWorkspace/verilator-root"
  mkdir -p "${compat_root}/bin"
  ln -sfn /usr/share/verilator/include "${compat_root}/include"
  ln -sfn /usr/bin/verilator_bin "${compat_root}/bin/verilator_bin"
  for tool in verilator_includer verilator_ccache_report verilator_difftree; do
    ln -sfn "/usr/share/verilator/bin/${tool}" "${compat_root}/bin/${tool}"
  done
  export VERILATOR_ROOT="${compat_root}"
fi
run_command="Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium"
for argument in "$@"; do
  escaped="${argument//\\/\\\\}"
  escaped="${escaped//\"/\\\"}"
  run_command+=" \"${escaped}\""
done
exec sbt -batch 'set Test / run / javaOptions := Seq("-Xmx24G", "-XX:+UseG1GC")' "${run_command}"

set -euo pipefail

LOG_FILE="test-log.txt"
TS="$(date '+%Y-%m-%d %H:%M:%S')"

echo -e "\n===== ${TS} ====="                   >> "${LOG_FILE}"
cabal test --test-show-details=direct 2>&1 | tee -a "${LOG_FILE}"

STATUS=$?
COMMIT_NO=$(git rev-list --count HEAD)
TEST_NO=$(grep -c "^### BEGIN TEST" "${LOG_FILE}")
if [ ${STATUS} -eq 0 ]; then
  IMPL_FLAG=1
else
  IMPL_FLAG=0
fi

git add .
git commit -m "commit ${COMMIT_NO}  test ${TEST_NO}  implementation ${IMPL_FLAG}"
git push origin HEAD
exit ${STATUS}

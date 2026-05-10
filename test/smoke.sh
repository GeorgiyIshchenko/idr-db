#!/usr/bin/env sh

set -eu

idris2 --build ../zRepl.ipkg

OUTPUT_FILE="$(mktemp)"

../build/exec/zrepl < ../test/smoke/input.txt > "$OUTPUT_FILE"

check_contains() {
  expected="$1"

  if ! grep -Fq "$expected" "$OUTPUT_FILE"; then
    echo "Smoke test failed."
    echo "Expected output to contain:"
    echo "$expected"
    echo ""
    echo "Actual output:"
    cat "$OUTPUT_FILE"
    rm -f "$OUTPUT_FILE"
    exit 1
  fi
}

check_contains "Команды:"
check_contains "Таблица users успешно создана."
check_contains "Запись добавлена в таблицу users."

check_contains "{ id = 812, name = Denis, surname = is2, city = SPB }"
check_contains "{ id = 495, name = Alexey, surname = Idr, city = Moscow }"

check_contains "Сводка по базе данных:"
check_contains "Таблиц: 1"
check_contains "Всего записей: 2"
check_contains "- users | колонок: 4 | записей: 2"

rm -f "$OUTPUT_FILE"

echo "Smoke test passed."

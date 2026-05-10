# In-memory база данных

### Поддерживаемые типы

- `INT`
- `STRING`

### Поддерживаемые комманды

- `help`
- `create-table <table> <col1> <TYPE> <pk|-> <col2> <TYPE> <pk|->`
- `insert <table> <value1> <value2>`
- `last <table>`
- `all <table>`
- `find <table>`
- `quit`

### Сборка

```bash
pack build zRepl
pack run zRepl
```

### Пример запуска

```bash

help

create-table users id INT pk name STRING - surname STRING - city STRING -

insert users 495 Alexey Idr Moscow
insert users 812 Denis is2 SPB

last users
all users
find users 495
summary
quit

```
CREATE TABLE id_counts AS
  SELECT
    column0 AS id,
    COUNT(column0) AS count
  FROM read_csv('input/01.txt')
  GROUP BY column0;

SELECT product(id) AS part_1
FROM (
  SELECT id
  FROM id_counts
  ORDER BY count DESC
  LIMIT 3
);

SELECT product(id) AS part_2
FROM (
  SELECT id
  FROM id_counts
  ORDER BY count ASC
  LIMIT 3
);

WITH RECURSIVE ages(x) AS (
  SELECT CAST(MIN(entry_age) AS INTEGER) FROM member
  UNION ALL
  SELECT x + 1 FROM ages WHERE x < (SELECT CAST(MAX(exit_age) AS INTEGER) FROM member)
)
SELECT a.x AS age,
       SUM(MIN(m.exit_age, a.x + 1) - MAX(m.entry_age, a.x)) AS exposure,
       SUM(CASE WHEN m.cause = 'withdrawal' AND m.exit_age < a.x + 1 THEN 1 ELSE 0 END) AS withdrawals,
       SUM(CASE WHEN m.cause = 'disability' AND m.exit_age < a.x + 1 THEN 1 ELSE 0 END) AS disabilities,
       SUM(CASE WHEN m.cause = 'death' AND m.exit_age < a.x + 1 THEN 1 ELSE 0 END) AS deaths
FROM ages a JOIN member m ON m.entry_age < a.x + 1 AND m.exit_age > a.x
GROUP BY a.x
ORDER BY a.x

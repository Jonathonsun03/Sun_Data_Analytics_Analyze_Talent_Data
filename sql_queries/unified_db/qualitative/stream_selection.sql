-- One row per eligible live stream with chat. Parameter 1 is the allowed talent codes.
WITH videos AS (
    SELECT v.video_id, v.talent_code, v.title, t.talent_name,
           CAST(COALESCE(v.actual_start_at, v.published_at) AS DATE) AS stream_date,
           ROUND(v.duration_seconds / 60)::INTEGER AS minutes
    FROM catalog.videos v
    JOIN catalog.talents t USING (talent_code)
    WHERE v.content_type = 'live' AND v.talent_code IN (SELECT unnest(?))
), messages AS (
    SELECT m.video_id, m.talent_code, m.user_id, m.message_type,
           NULLIF(TRIM(REPLACE(m.paid_currency, chr(160), ' ')), '') AS currency,
           m.paid_amount_value AS amount
    FROM text.chat_messages m
    SEMI JOIN videos USING (video_id, talent_code)
), chat AS (
    SELECT video_id, talent_code, count(*) AS messages,
           count(DISTINCT NULLIF(user_id, '')) AS participants,
           count(*) FILTER (WHERE message_type = 'paid_message') AS paid
    FROM messages GROUP BY video_id, talent_code
), subtitles AS (
    SELECT DISTINCT video_id, talent_code FROM text.subtitle_units
    SEMI JOIN videos USING (video_id, talent_code)
), amounts AS (
    SELECT video_id, talent_code, currency, min(amount) AS low, max(amount) AS high,
           median(amount) AS midpoint, sum(amount) AS total
    FROM messages
    WHERE message_type = 'paid_message' AND amount > 0 AND currency IS NOT NULL
    GROUP BY video_id, talent_code, currency
), payments AS (
    SELECT video_id, talent_code,
           json_group_object(currency, json_object('min', low, 'max', high,
               'median', midpoint, 'total', total)) AS amounts
    FROM amounts GROUP BY video_id, talent_code
)
SELECT v.video_id AS id, v.talent_code AS channel, v.talent_name AS name, v.title,
       v.stream_date AS date, v.minutes, c.messages, c.participants, c.paid, p.amounts, s.video_id IS NOT NULL AS subtitles
FROM videos v JOIN chat c USING (video_id, talent_code)
LEFT JOIN payments p USING (video_id, talent_code)
LEFT JOIN subtitles s USING (video_id, talent_code)
ORDER BY v.stream_date DESC, v.video_id

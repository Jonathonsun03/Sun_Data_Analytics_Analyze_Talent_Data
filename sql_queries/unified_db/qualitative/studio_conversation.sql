-- Chronological review context. Only chat is eligible as a target.
WITH selected AS (
    SELECT video_id, talent_code
    FROM catalog.videos WHERE video_id IN (SELECT unnest(?)) AND content_type = 'live'
), conversation AS (
    SELECT video_id, talent_code, time_in_seconds AS seconds, 'chat' AS source,
           message_key AS record_id, username AS speaker, message AS body
    FROM text.chat_messages SEMI JOIN selected USING (video_id, talent_code)
    UNION ALL
    SELECT video_id, talent_code,
           TRY_CAST(split_part(subtitle_start, ':', 1) AS DOUBLE) * 3600 +
           TRY_CAST(split_part(subtitle_start, ':', 2) AS DOUBLE) * 60 +
           TRY_CAST(split_part(subtitle_start, ':', 3) AS DOUBLE),
           'subtitle', subtitle_unit_key, NULL, subtitle_text
    FROM text.subtitle_units SEMI JOIN selected USING (video_id, talent_code)
)
SELECT video_id, talent_code, seconds, source, record_id, speaker, body
FROM conversation
WHERE isfinite(seconds) AND trim(body) <> '' AND record_id IS NOT NULL
ORDER BY video_id, seconds, source, record_id

CREATE TABLE new_headers(
       message_id TEXT PRIMARY KEY,
       in_reply_to TEXT,
       mime_type TEXT,
       subject TEXT,
       date DATE,
       reference_ids TEXT);

INSERT INTO new_headers SELECT message_id, in_reply_to, mime_type, subject, date, NULL FROM headers;

DROP TABLE headers;

ALTER TABLE new_headers RENAME TO headers;

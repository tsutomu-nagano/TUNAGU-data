CREATE TABLE file_relations (
    key_hash         VARCHAR(64) NOT NULL,
    seq_no           INTEGER NOT NULL,
    statinfid        VARCHAR(20) NOT NULL,
    survey_date_from VARCHAR(6),
    survey_date_to   VARCHAR(6),
    format           VARCHAR(20),
    relation_type    VARCHAR(50) NOT NULL,

    PRIMARY KEY (statinfid, relation_type)
);
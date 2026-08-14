CREATE TABLE group_types (
    id BIGSERIAL PRIMARY KEY,
    code VARCHAR(50) NOT NULL UNIQUE,
    name VARCHAR(255) NOT NULL
);

INSERT INTO group_types (code, name)
VALUES
    ('time', '時間'),
    ('region', '地域');
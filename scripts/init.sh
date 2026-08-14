
docker run --rm \
  --env-file .env.local \
  postgres:18 \
  psql \
  -v ON_ERROR_STOP=1 \
  -c "DROP SCHEMA public CASCADE; CREATE SCHEMA public;"
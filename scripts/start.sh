#!/bin/bash
# =============================================================================
# start.sh
# Full daily trading run:
#   1. Fetch credentials from GCP Secret Manager
#   2. Start ib-gateway-service
#   3. Send login request with credentials (+ TOTP secret if configured)
#   4. Wait for IBKR authentication
#   5. Run quant_trader.R
#   6. On exit (success or failure): stop ib-gateway-service and sync outputs
#      to Google Drive
#
# Deployed on the VM at ~/ib-gateway/start.sh (cron: 15 10 * * 1-5).
# To update: cp ~/quant_trading/scripts/start.sh ~/ib-gateway/start.sh
# =============================================================================

set -e

PROJECT_ID="quant-trading-490603"
METADATA_URL="http://metadata.google.internal/computeMetadata/v1"

# Set timezone to AEST/AEDT
export TZ="Australia/Sydney"

# Always stop the gateway and sync outputs on exit, even after a failure,
# so logs from failed runs still reach Google Drive. Keeps the exit code.
cleanup() {
  local rc=$?
  echo "[$(date)] Cleaning up (exit code ${rc})..."
  docker stop ib-gateway 2>/dev/null || true
  docker rm ib-gateway 2>/dev/null || true
  echo "[$(date)] Syncing outputs to Google Drive..."
  rclone sync ~/quant_trading/outputs/live_trading/ gdrive: --log-level INFO --exclude "cron.log" \
    || echo "[$(date)] WARNING: rclone sync failed."
  echo "[$(date)] Run finished with exit code ${rc}."
  exit $rc
}
trap cleanup EXIT

# Fetch access token from VM metadata
echo "[$(date)] Fetching GCP access token..."
TOKEN=$(curl -s "${METADATA_URL}/instance/service-accounts/default/token" \
  -H "Metadata-Flavor: Google" | python3 -c "import sys,json; print(json.load(sys.stdin)['access_token'])")

# Helper function to fetch and decode a secret — exits on error
get_secret() {
  local secret_name=$1
  curl -s \
    -H "Authorization: Bearer $TOKEN" \
    "https://secretmanager.googleapis.com/v1/projects/${PROJECT_ID}/secrets/${secret_name}/versions/latest:access" \
    | python3 -c "import sys,json,base64; print(base64.b64decode(json.load(sys.stdin)['payload']['data']).decode('utf-8'))"
}

# Helper function to fetch a secret safely — returns empty string if not found
get_secret_optional() {
  local secret_name=$1
  curl -s \
    -H "Authorization: Bearer $TOKEN" \
    "https://secretmanager.googleapis.com/v1/projects/${PROJECT_ID}/secrets/${secret_name}/versions/latest:access" \
    | python3 -c "
import sys,json,base64
d=json.load(sys.stdin)
if 'payload' in d:
    print(base64.b64decode(d['payload']['data']).decode('utf-8'))
else:
    print('')
" 2>/dev/null || echo ""
}

# Fetch all credentials from Secret Manager
echo "[$(date)] Fetching credentials from Secret Manager..."
IBKR_USERNAME=$(get_secret "IBKR_USERNAME")
IBKR_PASSWORD=$(get_secret "IBKR_PASSWORD")
IBKR_TOTP_SECRET=$(get_secret_optional "IBKR_TOTP_SECRET")
export IBKR_ACCOUNT_ID=$(get_secret "IBKR_ACCOUNT_ID")
export GMAIL_APP_PASSWORD=$(get_secret "GMAIL_APP_PASSWORD")
export ALERT_EMAIL=$(get_secret "ALERT_EMAIL")
echo "[$(date)] Credentials fetched successfully."

# Stop any existing container
echo "[$(date)] Stopping any existing ib-gateway-service container..."
docker stop ib-gateway 2>/dev/null || true
docker rm ib-gateway 2>/dev/null || true

# Start ib-gateway-service (no credentials at startup)
echo "[$(date)] Starting ib-gateway-service..."
docker run -d \
  --name ib-gateway \
  --restart unless-stopped \
  -p 127.0.0.1:5000:5000 \
  -p 127.0.0.1:5050:5050 \
  mjherrma/ib-gateway-service:latest

# Wait for Node.js server to be ready
echo "[$(date)] Waiting for ib-gateway-service to start..."
sleep 10

# Start the IB Gateway process inside the container
echo "[$(date)] Starting IB Gateway process..."
START_RESPONSE=$(curl -s -X POST http://localhost:5050/api/service)
echo "[$(date)] Start response: ${START_RESPONSE}"

# Wait for IB Gateway process to initialise
echo "[$(date)] Waiting for IB Gateway process to initialise..."
sleep 20

# Trigger login with credentials (+ TOTP secret if configured)
echo "[$(date)] Sending login request to ib-gateway-service..."
if [ -n "${IBKR_TOTP_SECRET}" ]; then
  LOGIN_BODY="{\"username\":\"${IBKR_USERNAME}\",\"password\":\"${IBKR_PASSWORD}\",\"totpSecret\":\"${IBKR_TOTP_SECRET}\"}"
else
  LOGIN_BODY="{\"username\":\"${IBKR_USERNAME}\",\"password\":\"${IBKR_PASSWORD}\"}"
fi

LOGIN_RESPONSE=$(curl -s -X PUT \
  -H "Content-Type: application/json" \
  -d "${LOGIN_BODY}" \
  http://localhost:5050/api/service)

echo "[$(date)] Login response: ${LOGIN_RESPONSE}"

# Wait for IBKR gateway to authenticate
echo "[$(date)] Waiting for IBKR gateway to authenticate..."
MAX_ATTEMPTS=24
ATTEMPT=0
while [ $ATTEMPT -lt $MAX_ATTEMPTS ]; do
  STATUS=$(curl -s -k https://localhost:5000/v1/api/tickle 2>/dev/null | \
    python3 -c "import sys,json; d=json.load(sys.stdin); print(d.get('iserver',{}).get('authStatus',{}).get('authenticated','false'))" 2>/dev/null || echo "false")

  if [ "$STATUS" = "True" ] || [ "$STATUS" = "true" ]; then
    echo "[$(date)] Gateway authenticated successfully."
    break
  fi

  ATTEMPT=$((ATTEMPT + 1))
  echo "[$(date)] Waiting for authentication... attempt ${ATTEMPT}/${MAX_ATTEMPTS}"
  sleep 5
done

if [ $ATTEMPT -eq $MAX_ATTEMPTS ]; then
  echo "[$(date)] ERROR: Gateway failed to authenticate after 2 minutes. Aborting."
  exit 1
fi

# Run quant_trader.R
echo "[$(date)] Running quant_trader.R..."
cd ~/quant_trading && Rscript R/live_trading/quant_trader.R
echo "[$(date)] quant_trader.R completed."

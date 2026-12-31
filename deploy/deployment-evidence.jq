def review_keys: [
  "app_filing", "channel_materials", "content_service_license",
  "cross_border_arrangement", "graded_protection", "operating_license",
  "privacy_compliance_audit", "privacy_impact_assessment",
  "public_security_filing", "security_assessment", "website_filing"
];
def text: type == "string" and test("[^[:space:]]");
def digest: type == "string" and test("^[0-9a-f]{64}$");
def date_only:
  type == "string" and test("^[0-9]{4}-[0-9]{2}-[0-9]{2}$") and
  (. as $date |
    (try (strptime("%Y-%m-%d") | mktime | strftime("%Y-%m-%d")) catch "") == $date);
def attachment:
  type == "string" and test("^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)*$") and
  all(split("/")[]; . != "." and . != "..");

def valid_review($today):
  type == "object" and (.basis | text) and (.responsible_party | text) and
  (.verified_on | date_only) and (.review_due_on | date_only) and
  .verified_on <= $today and $today <= .review_due_on and
  if .status == "READY" then
    has("material_valid_until") and
    (.material_valid_until == null or
      ((.material_valid_until | date_only) and $today <= .material_valid_until)) and
    (.evidence_path | attachment) and (.evidence_sha256 | digest)
  else .status == "NOT_APPLICABLE_WITH_BASIS"
  end;

def reviews($today):
  if length != 1 then error("expected one reviewed deployment evidence object")
  else .[0] end |
  if type != "object" or .schema_version != 1 or (.operating_scope | text | not)
     or (.deployment_sha256 | digest | not) or (.reviews | type) != "object"
  then error("invalid deployment evidence schema")
  else . end |
  if (.reviews | keys) != review_keys
  then error("deployment obligations are missing or unrecognized")
  else . end |
  . as $evidence | ($evidence.reviews | to_entries | map(
    select(.value | valid_review($today) | not) | .key
  )) as $invalid |
  if $invalid != [] then
    error("unverified, missing, invalid or expired review: " + ($invalid | join(", ")))
  else $evidence end;

# Stable approval projection, using the already-selected Compose services.
# Keys are runtime switches consumed by the application, not credential names.
def policy:
  (.environment // {}) |
  with_entries(select(.key as $key | ([
    "IMBOY_PRODUCT_PROFILE", "IMBOY_PRODUCT_EXPERIENCE", "IMBOY_E2EE_MODE",
    "IMBOY_FEATURE_E2EE", "IMBOY_TEXTGUARD_MODE", "IMBOY_FEATURE_CHANNEL", "IMBOY_FEATURE_CHANNEL_ORDER",
    "IMBOY_PAYMENT_GATEWAY_ENABLED", "IMBOY_PLUGIN_LIFECYCLE_ENABLED",
    "IMBOY_API_AUTH_SWITCH", "IMBOY_SMS_SWITCH", "IMBOY_SMS_PLATFORM",
    "IMBOY_EB_DIRECT_ENABLED", "IMBOY_UPLOAD_BACKEND", "IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE",
    "IMBOY_TALK_RECORD_JOB_WORKER_ENABLED", "IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED"
  ] | index($key)) != null)) |
  if all(.[]; type == "string" or type == "boolean" or . == null) then .
  else error("invalid deployment policy field") end;

# Retain observable endpoints without URI userinfo, query or fragments. Actual
# provider account/tenant and runtime database policy still need site evidence.
def endpoint:
  if type != "string" then .
  elif test("^[A-Za-z][A-Za-z0-9+.-]*://[^/?#]+") then
    capture("^(?<scheme>[A-Za-z][A-Za-z0-9+.-]*://)(?<authority>[^/?#]+)") |
    .scheme + (.authority | split("@") | last)
  else . end;
def visible_endpoints:
  (.environment // {}) |
  with_entries(select(.key as $key | ([
    "API_DOMAIN", "ADMIN_DOMAIN", "CS_WIDGET_DOMAIN", "RTC_DOMAIN", "TURN_DOMAIN",
    "IMBOY_BASE_URL", "IMBOY_WIDGET_BASE_URL", "IMBOY_WIDGET_DOMAIN",
    "IMBOY_GARAGE_ENDPOINT", "IMBOY_LIVEKIT_WS_URL", "IMBOY_SMTP_RELAY",
    "IMBOY_YJSMS_URL", "IMBOY_UPTRACE_OTLP_ENDPOINT", "IMBOY_UPTRACE_DSN", "SENTRY_DSN"
  ] | index($key)) != null) | .value |= endpoint);

def immutable_image:
  type == "string" and test("^[A-Za-z0-9][A-Za-z0-9._/:-]*@sha256:[0-9a-f]{64}$");

def projection($layout; $profile; $profiles; $sources; $backend):
  if length != 1 then error("expected one resolved Compose model") else .[0] end |
  if type != "object" or (.name | text | not) or (.services | type) != "object"
     or (.services | has($backend) | not)
  then error("resolved Compose deployment identity missing")
  else . end |
  {
    layout: $layout,
    profile: $profile,
    project: .name,
    active_profiles: ($profiles | split(",") | map(select(length > 0)) | unique),
    compose_sources_sha256: ($sources | split(",")),
    services: (.services | with_entries(.value |= (
      if (.image | immutable_image | not) or has("build")
      then error("immutable resolved Compose image required")
      else {
        image,
        declared_profiles: ((.profiles // []) | unique),
        ports: ((.ports // []) | map({host_ip, published, target, protocol, mode}) | unique),
        policy: policy,
        endpoints: visible_endpoints
      }
      end
    )))
  };

$ARGS.named as $options |
if $options.mode == "reviews" then reviews($options.today)
else projection($options.layout; $options.profile; $options.profiles;
                $options.sources; $options.backend)
end

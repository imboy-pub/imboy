-- IMBoy Journal C2C cutover mapping (expand-only).
-- Renumbered after migrations 00000297-00000312 were allocated by the
-- already-merged Application Integration release. Keep the schema contract
-- unchanged; only the globally unique migration version changes.
CREATE TABLE public.msg_journal_c2c_cutover (
    partition_key text NOT NULL,
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    journal_start_seq bigint NOT NULL CHECK (journal_start_seq > 0),
    conv_start_seq bigint NOT NULL CHECK (conv_start_seq > 0),
    legacy_high_water_seq bigint NOT NULL CHECK (legacy_high_water_seq >= 0),
    schema_version integer NOT NULL DEFAULT 1 CHECK (schema_version = 1),
    state text NOT NULL DEFAULT 'prepared' CHECK (state IN ('prepared', 'active', 'retired')),
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    activated_at timestamptz,
    PRIMARY KEY (partition_key, cutover_epoch),
    CHECK (conv_start_seq = legacy_high_water_seq + 1),
    CHECK ((state = 'prepared' AND activated_at IS NULL) OR
           (state IN ('active', 'retired') AND activated_at IS NOT NULL))
);

CREATE UNIQUE INDEX uq_msg_journal_c2c_one_active_cutover
    ON public.msg_journal_c2c_cutover (partition_key)
    WHERE state = 'active';

CREATE FUNCTION public.fn_msg_journal_c2c_cutover_immutable()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
    IF TG_OP = 'DELETE' THEN
        RAISE EXCEPTION 'Journal C2C cutover mappings are immutable' USING ERRCODE = '55000';
    END IF;
    IF OLD.partition_key IS DISTINCT FROM NEW.partition_key
       OR OLD.cutover_epoch IS DISTINCT FROM NEW.cutover_epoch
       OR OLD.journal_start_seq IS DISTINCT FROM NEW.journal_start_seq
       OR OLD.conv_start_seq IS DISTINCT FROM NEW.conv_start_seq
       OR OLD.legacy_high_water_seq IS DISTINCT FROM NEW.legacy_high_water_seq
       OR OLD.schema_version IS DISTINCT FROM NEW.schema_version
       OR OLD.created_at IS DISTINCT FROM NEW.created_at THEN
        RAISE EXCEPTION 'Journal C2C cutover mapping fields are immutable' USING ERRCODE = '55000';
    END IF;
    IF OLD.state = 'prepared' AND NEW.state = 'active' AND NEW.activated_at IS NOT NULL THEN
        RETURN NEW;
    END IF;
    IF OLD.state = 'active' AND NEW.state = 'retired' AND NEW.activated_at = OLD.activated_at THEN
        RETURN NEW;
    END IF;
    RAISE EXCEPTION 'invalid Journal C2C cutover state transition' USING ERRCODE = '55000';
END $$;

CREATE TRIGGER trg_msg_journal_c2c_cutover_immutable
    BEFORE UPDATE OR DELETE ON public.msg_journal_c2c_cutover
    FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2c_cutover_immutable();

COMMENT ON TABLE public.msg_journal_c2c_cutover IS
    'Immutable per-conversation Journal partition_seq to legacy conv_seq cutover origins; state transitions are fenced.';
COMMENT ON COLUMN public.msg_journal_c2c_cutover.journal_start_seq IS
    'First Journal partition_seq owned by this cutover epoch.';
COMMENT ON COLUMN public.msg_journal_c2c_cutover.conv_start_seq IS
    'First conv_seq assigned to the first Journal event; must equal legacy_high_water_seq + 1.';
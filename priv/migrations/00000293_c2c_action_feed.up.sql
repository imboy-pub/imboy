-- Wait for receipt writers that have already started. The migration runner
-- holds this lock through seed and trigger installation in one transaction.
LOCK TABLE public.c2c_action_receipt IN SHARE ROW EXCLUSIVE MODE;
--;
CREATE TABLE public.c2c_action_feed (
    account_uid bigint NOT NULL CHECK (account_uid > 0),
    action_seq bigint NOT NULL CHECK (action_seq > 0),
    request_id varchar(50) NOT NULL REFERENCES public.c2c_action_receipt(request_id) ON DELETE CASCADE,
    PRIMARY KEY (account_uid, action_seq),
    UNIQUE (account_uid, request_id)
);
--;
CREATE INDEX i_c2c_action_feed_request ON public.c2c_action_feed (request_id);
--;
-- Seed existing authoritative facts. Keep a previous migration's counter
-- floor so clients with a saved cursor see an idempotent replay after down/up.
WITH participants AS (
    SELECT u.account_uid, r.request_id, r.accepted_at
    FROM public.c2c_action_receipt AS r
    CROSS JOIN LATERAL (
        SELECT r.actor_uid AS account_uid
        UNION SELECT r.peer_uid
    ) AS u
    WHERE u.account_uid > 0
      AND (r.action = 'revoke' OR r.consumed_at IS NOT NULL)
), seeded AS (
    INSERT INTO public.c2c_action_feed (account_uid, action_seq, request_id)
    SELECT p.account_uid,
           COALESCE(s.seq, 0) + row_number() OVER (
               PARTITION BY p.account_uid ORDER BY p.accepted_at, p.request_id
           ),
           p.request_id
    FROM participants AS p
    LEFT JOIN public.msg_store_seq AS s ON s.conv_key = 'c2ca:' || p.account_uid::text
    RETURNING account_uid, action_seq
)
INSERT INTO public.msg_store_seq (conv_key, seq)
SELECT 'c2ca:' || account_uid::text, max(action_seq)
FROM seeded
GROUP BY account_uid
ON CONFLICT (conv_key) DO UPDATE SET seq = greatest(public.msg_store_seq.seq, EXCLUDED.seq);

--;
CREATE FUNCTION public.publish_c2c_action_feed() RETURNS trigger
LANGUAGE plpgsql AS $c2c_action_feed$
DECLARE
    uid bigint;
    next_seq bigint;
BEGIN
    -- A revoke is authoritative at acceptance. An edit becomes authoritative
    -- only when consumed. A subsequent ACK of a revoke emits no second event.
    IF NEW.action <> 'revoke' AND NEW.consumed_at IS NULL THEN
        RETURN NULL;
    END IF;
    IF TG_OP = 'UPDATE' THEN
        IF OLD.action = 'revoke' OR OLD.consumed_at IS NOT NULL THEN
            RETURN NULL;
        END IF;
    END IF;

    FOR uid IN
        SELECT participant
        FROM unnest(ARRAY[NEW.actor_uid, NEW.peer_uid]) AS u(participant)
        WHERE participant > 0
        GROUP BY participant
        ORDER BY participant
    LOOP
        INSERT INTO public.msg_store_seq AS counters (conv_key, seq)
        VALUES ('c2ca:' || uid::text, 1)
        ON CONFLICT (conv_key) DO UPDATE SET seq = counters.seq + 1
        RETURNING seq INTO next_seq;

        INSERT INTO public.c2c_action_feed (account_uid, action_seq, request_id)
        VALUES (uid, next_seq, NEW.request_id);
    END LOOP;

    RETURN NULL;
END;
$c2c_action_feed$;
--;
-- Run after receipt/history mutations so old and new writers acquire the
-- account counters last. Counter row locks serialize publication until commit.
CREATE CONSTRAINT TRIGGER c2c_action_feed_publish
AFTER INSERT OR UPDATE OF consumed_at ON public.c2c_action_receipt
DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.publish_c2c_action_feed();

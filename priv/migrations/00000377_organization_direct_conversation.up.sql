-- An organization-scoped direct conversation is keyed by an unordered Human pair.
CREATE TABLE public.organization_direct_conversation (
    id bigint PRIMARY KEY,
    organization_id bigint NOT NULL REFERENCES public.organization(id) ON DELETE CASCADE,
    user_id_low bigint NOT NULL,
    user_id_high bigint NOT NULL,
    created_at timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    CONSTRAINT ck_organization_direct_conversation_pair
        CHECK (user_id_low > 0 AND user_id_low < user_id_high),
    CONSTRAINT uq_organization_direct_conversation_pair
        UNIQUE (organization_id, user_id_low, user_id_high)
);

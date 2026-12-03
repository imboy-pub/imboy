-- BE03 down: drop the third-party integration organization binding table.
-- Fail-closed: the ibs_ auth boundary clauses in
-- enterprise_internal_access_repo reference this table; after this down,
-- ibs_ domain authentication degrades to {error, security_gate_closed} at
-- resolution (deny-by-default), while the App (ib_int_) domain is untouched.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.

DROP TABLE IF EXISTS enterprise_integration_org_binding;

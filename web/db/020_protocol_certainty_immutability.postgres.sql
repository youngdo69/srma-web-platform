CREATE FUNCTION guard_protocol_certainty_immutable() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN RAISE EXCEPTION 'Protocol amendments and certainty assessments are immutable'; END $$;
-- NEXT
CREATE TRIGGER protocol_amendment_no_update BEFORE UPDATE OR DELETE ON protocol_amendments FOR EACH ROW EXECUTE FUNCTION guard_protocol_certainty_immutable();
-- NEXT
CREATE TRIGGER certainty_no_update BEFORE UPDATE OR DELETE ON certainty_assessments FOR EACH ROW EXECUTE FUNCTION guard_protocol_certainty_immutable();

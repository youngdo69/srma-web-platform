CREATE TRIGGER protocol_amendment_no_update BEFORE UPDATE ON protocol_amendments BEGIN SELECT RAISE(ABORT,'Protocol amendments are immutable'); END;
-- NEXT
CREATE TRIGGER protocol_amendment_no_delete BEFORE DELETE ON protocol_amendments BEGIN SELECT RAISE(ABORT,'Protocol amendments are immutable'); END;
-- NEXT
CREATE TRIGGER certainty_no_update BEFORE UPDATE ON certainty_assessments BEGIN SELECT RAISE(ABORT,'Certainty assessments are immutable'); END;
-- NEXT
CREATE TRIGGER certainty_no_delete BEFORE DELETE ON certainty_assessments BEGIN SELECT RAISE(ABORT,'Certainty assessments are immutable'); END;

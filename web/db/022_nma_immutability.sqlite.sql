CREATE TRIGGER nma_no_update BEFORE UPDATE ON nma_versions BEGIN SELECT RAISE(ABORT,'Network analysis lineage is immutable'); END;
-- NEXT
CREATE TRIGGER nma_no_delete BEFORE DELETE ON nma_versions BEGIN SELECT RAISE(ABORT,'Network analysis lineage is immutable'); END;

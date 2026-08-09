DECLARE
    column_type VARCHAR2(128);
BEGIN
    SELECT data_type INTO column_type FROM all_tab_columns
    WHERE owner = 'BACKWASM' AND table_name = 'PATCH_VERSIONS'
    AND column_name = 'DATA';
    IF column_type = 'JSON' THEN
        EXECUTE IMMEDIATE 'ALTER TABLE patch_versions ADD (data_text CLOB)';
        EXECUTE IMMEDIATE
            'UPDATE patch_versions SET data_text = JSON_SERIALIZE(data RETURNING CLOB)';
        EXECUTE IMMEDIATE 'ALTER TABLE patch_versions DROP COLUMN data';
        EXECUTE IMMEDIATE 'ALTER TABLE patch_versions RENAME COLUMN data_text TO data';
        EXECUTE IMMEDIATE 'ALTER TABLE patch_versions MODIFY (data NOT NULL)';
        EXECUTE IMMEDIATE
            'ALTER TABLE patch_versions ADD CONSTRAINT chk_patch_versions_data CHECK (data IS JSON)';
    END IF;
END;
/

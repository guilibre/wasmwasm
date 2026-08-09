ALTER TABLE users MODIFY (
    created_at DEFAULT SYS_EXTRACT_UTC (SYSTIMESTAMP)
);

ALTER TABLE patches MODIFY (
    created_at DEFAULT SYS_EXTRACT_UTC (SYSTIMESTAMP),
    updated_at DEFAULT SYS_EXTRACT_UTC (SYSTIMESTAMP)
);

ALTER TABLE patch_versions MODIFY (
    created_at DEFAULT SYS_EXTRACT_UTC (SYSTIMESTAMP)
);

ALTER TABLE patches ADD (
    source_patch_id NUMBER,
    source_title VARCHAR2(120),
    source_owner VARCHAR2(50),
    origin_patch_id NUMBER,
    origin_title VARCHAR2(120),
    origin_owner VARCHAR2(50)
);

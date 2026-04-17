-- MSSQL trigger to delete records whose timestamp is older than 6 months.
-- Replace dbo.YourTable and CreatedAt with your table and timestamp column.

IF OBJECT_ID('dbo.trg_YourTable_DeleteOldRecords', 'TR') IS NOT NULL
    DROP TRIGGER dbo.trg_YourTable_DeleteOldRecords;
GO

CREATE TRIGGER dbo.trg_YourTable_DeleteOldRecords
ON dbo.YourTable
AFTER INSERT
AS
BEGIN
    SET NOCOUNT ON;

    DELETE FROM dbo.YourTable
    WHERE CreatedAt < DATEADD(MONTH, -6, SYSUTCDATETIME());
END;
GO

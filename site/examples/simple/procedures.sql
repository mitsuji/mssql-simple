-- Adds a customer; the new id is an output parameter. Returns 1 (and adds
-- nothing) when a customer of the name exists.
CREATE OR ALTER PROCEDURE dbo.add_customer
  @name  nvarchar(100),
  @email nvarchar(200) = NULL,
  @id    int OUTPUT
AS
BEGIN
  SET NOCOUNT ON;
  IF EXISTS (SELECT 1 FROM dbo.customers WHERE name = @name) RETURN 1;
  INSERT INTO dbo.customers (name, email) VALUES (@name, @email);
  SET @id = SCOPE_IDENTITY();
  RETURN 0;
END
GO

-- Two result sets: the customers with an email of the domain, then their
-- number.
CREATE OR ALTER PROCEDURE dbo.customers_of_domain
  @domain nvarchar(100)
AS
BEGIN
  SET NOCOUNT ON;
  SELECT id, name, email, created_at FROM dbo.customers
    WHERE email LIKE N'%@' + @domain ORDER BY id;
  SELECT COUNT(*) FROM dbo.customers WHERE email LIKE N'%@' + @domain;
END
GO

-- A table type, for a table-valued parameter.
DROP PROCEDURE IF EXISTS dbo.customers_by_ids;
DROP TYPE IF EXISTS dbo.id_list;
CREATE TYPE dbo.id_list AS TABLE (id int PRIMARY KEY);
GO

CREATE PROCEDURE dbo.customers_by_ids
  @ids dbo.id_list READONLY
AS
  SELECT c.id, c.name, c.email, c.created_at
    FROM dbo.customers c JOIN @ids i ON c.id = i.id
    ORDER BY c.id;
GO

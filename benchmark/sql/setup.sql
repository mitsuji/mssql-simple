-- The database of the benchmarks: run it with sqlcmd -i, or with any client
-- that sends the batches between GO lines one by one.
--
--   dbo.employees  300,024 rows to read, in the shape of the employees sample
--                  database of MySQL (the one of the mysql-haskell benchmarks)
--   dbo.inserts    the table the insert benchmarks write to (12 columns of common types)
--   dbo.insert_row the table type of the TVP benchmark (the columns of inserts)

IF DB_ID(N'bench') IS NULL CREATE DATABASE bench;
GO
USE bench;
GO
DROP TABLE IF EXISTS dbo.employees;
DROP TABLE IF EXISTS dbo.inserts;
DROP TYPE IF EXISTS dbo.insert_row;
GO
CREATE TABLE dbo.employees (
  emp_no     int          NOT NULL PRIMARY KEY,
  birth_date date         NOT NULL,
  first_name nvarchar(14) NOT NULL,
  last_name  nvarchar(16) NOT NULL,
  gender     nchar(1)     NOT NULL,
  hire_date  date         NOT NULL
);
GO
-- The same values on every run: everything follows from emp_no.
WITH digits AS (SELECT d FROM (VALUES (0),(1),(2),(3),(4),(5),(6),(7),(8),(9)) v(d)),
     n AS (SELECT CAST(a.d + 10*b.d + 100*c.d + 1000*e.d + 10000*f.d + 100000*g.d AS bigint) AS i
           FROM digits a, digits b, digits c, digits e, digits f, digits g)
INSERT INTO dbo.employees (emp_no, birth_date, first_name, last_name, gender, hire_date)
SELECT CAST(10001 + i AS int),
       DATEADD(day, (i * 7919) % 4749, '1952-02-01'),
       CHOOSE(1 + (i * 31) % 12, N'Georgi', N'Bezalel', N'Parto', N'Chirstian', N'Kyoichi', N'Anneke',
                                 N'Tzvetan', N'Saniya', N'Sumant', N'Duangkaew', N'Mary', N'Patricio'),
       CHOOSE(1 + (i * 17) % 12, N'Facello', N'Simmel', N'Bamford', N'Koblick', N'Maliniak', N'Preusig',
                                 N'Zielinski', N'Kalloufi', N'Peac', N'Piveteau', N'Sluis', N'Bridgland'),
       CASE WHEN i % 5 < 3 THEN N'M' ELSE N'F' END,
       DATEADD(day, (i * 104729) % 6209, '1985-01-01')
FROM n
WHERE i < 300024;
GO
CREATE TABLE dbo.inserts (
  c01 int             NOT NULL,
  c02 bigint          NOT NULL,
  c03 smallint        NOT NULL,
  c04 bit             NOT NULL,
  c05 float           NOT NULL,
  c06 decimal(18, 4)  NOT NULL,
  c07 nvarchar(50)    NOT NULL,
  c08 nvarchar(200)   NULL,
  c09 varchar(50)     NOT NULL,
  c10 date            NOT NULL,
  c11 datetime2(3)    NOT NULL,
  c12 int             NULL
);
GO
CREATE TYPE dbo.insert_row AS TABLE (
  c01 int             NOT NULL,
  c02 bigint          NOT NULL,
  c03 smallint        NOT NULL,
  c04 bit             NOT NULL,
  c05 float           NOT NULL,
  c06 decimal(18, 4)  NOT NULL,
  c07 nvarchar(50)    NOT NULL,
  c08 nvarchar(200)   NULL,
  c09 varchar(50)     NOT NULL,
  c10 date            NOT NULL,
  c11 datetime2(3)    NOT NULL,
  c12 int             NULL
);
GO

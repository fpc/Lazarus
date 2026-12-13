This is the Lazarus database desktop, a database access tool for Lazarus

Current Features:
=================

- Connect to 
  DBase
  Firebird/Interbase
  MySQL 4.0, 4.1, 5.0
  PostGreSQL
  Oracle
  SQLite
  Any ODBC supported database

- Create data dictionaries for use in the Lazarus IDE or in your programs
  (make sure you install the lazdatadict package)
  - Create SQL queries from the data dictionary
  - Reverse engineer databases: tables, indexes, constraints, views,
    procedures, triggers, sequences, domains, exceptions, roles, grants,
    schemas and user types
  - Create CREATE and DROP scripts for a whole dictionary or database,
    in the SQL dialect of any supported database
  - Compare a dictionary with a database and create the script that
    changes the database to match the dictionary
  - Compare two dictionaries and create the migration script between them,
    in the SQL dialect of any supported database

- Export data to a variety of formats:
  - Text file with CSV (comma-separated values) 
  - Text file with Fixed-length fields 
  - DBF files
  - XML files
  - JSON files
  - RTF files
  - LaTeX tables
  - SQL insert/update statements

- Create Object Pascal code:
  - Transform a SQL statement to a pascal constant
  - Transform a SQL statement to a stringlist.
  - Create code to create a DBF file which can contain the result of your
    query 
  - Create a Class with properties corresponding to the fields in your query.
    Additionally, create a list corresponding with this class and code to
    load it.
  - Create a tiOPF class and associated visitors.

And more features to come.

Compilation currently requires fpc 2.3.1 (5 December 2007).

All database object kinds, SQL dialects, DDL and migration scripts need the data
dictionary units of FPC 3.3.1 or later. With older FPC versions only tables,
fields, indexes, foreign keys, sequences and domains are available.
To use all features with FPC 3.2.2, copy the files of
packages/fcl-db/src/datadict of FPC 3.3.1 to a directory, for example 3_2,
and add that directory to the unit search path of the project and of the
lazdatadict package.

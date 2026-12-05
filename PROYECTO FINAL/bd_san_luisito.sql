CREATE DATABASE SanLuisito_MatematicaDB;
GO

USE SanLuisito_MatematicaDB;
GO

-- 1. Tabla de Estudiantes (Matrícula)
CREATE TABLE Estudiante (
    CodigoAlumno VARCHAR(12) PRIMARY KEY,
    NombresApellidos VARCHAR(120) NOT NULL,
    Grado VARCHAR(15) NOT NULL DEFAULT '6.º Primaria',
    Seccion CHAR(1) NOT NULL CHECK (Seccion IN ('A', 'B', 'C', 'D')),
    FechaMatricula DATE NOT NULL DEFAULT GETDATE(),
    EstadoMatricula VARCHAR(20) NOT NULL DEFAULT 'Activo'
);
GO

-- 2. Tabla de Evaluaciones por Competencia Matemática
CREATE TABLE EvaluacionMatematica (
    IdEvaluacion INT IDENTITY(1,1) PRIMARY KEY,
    CodigoAlumno VARCHAR(12) NOT NULL FOREIGN KEY REFERENCES Estudiante(CodigoAlumno),
    NombreArea VARCHAR(30) NOT NULL DEFAULT 'Matemática',
    AreaEvaluada VARCHAR(25) NOT NULL CHECK (AreaEvaluada IN ('Aritmética', 'Álgebra', 'Geometría')),
    Nota DECIMAL(4,2) NOT NULL CHECK (Nota BETWEEN 0 AND 20),
    EstadoLogro AS (
        CASE 
            WHEN Nota >= 18 THEN 'AD - Logro Destacado'
            WHEN Nota >= 14 THEN 'A - Logro Esperado'
            WHEN Nota >= 11 THEN 'B - En Proceso'
            ELSE 'C - En Inicio'
        END
    ) PERSISTED,
    FechaEvaluacion DATE NOT NULL DEFAULT GETDATE()
);
GO

-- 3. Tabla de Solicitudes Académicas
CREATE TABLE SolicitudAcademica (
    IdSolicitud INT IDENTITY(1,1) PRIMARY KEY,
    CodigoAlumno VARCHAR(12) NOT NULL FOREIGN KEY REFERENCES Estudiante(CodigoAlumno),
    TipoSolicitud VARCHAR(50) NOT NULL,
    AreaEnfoque VARCHAR(25) NOT NULL,
    Descripcion VARCHAR(300) NOT NULL,
    EstadoSolicitud VARCHAR(25) NOT NULL DEFAULT 'Pendiente',
    FechaRegistro DATETIME NOT NULL DEFAULT GETDATE()
);
GO

-- 4. Poblado automático: 25 alumnos por sección (A, B, C, D) = 100 alumnos
DECLARE @Secciones TABLE (Sec CHAR(1));
INSERT INTO @Secciones VALUES ('A'), ('B'), ('C'), ('D');

DECLARE @Sec CHAR(1);
DECLARE @i INT;
DECLARE @Cod VARCHAR(12);
DECLARE @Nombre VARCHAR(120);
DECLARE @NotaArit DECIMAL(4,2);
DECLARE @NotaAlg DECIMAL(4,2);
DECLARE @NotaGeom DECIMAL(4,2);

DECLARE cur_sec CURSOR FOR SELECT Sec FROM @Secciones;
OPEN cur_sec;
FETCH NEXT FROM cur_sec INTO @Sec;

WHILE @@FETCH_STATUS = 0
BEGIN
    SET @i = 1;
    WHILE @i <= 25
    BEGIN
        SET @Cod = CONCAT('SL26-', @Sec, RIGHT('00' + CAST(@i AS VARCHAR(2)), 2));
        SET @Nombre = CONCAT('Estudiante ', @Sec, '-', RIGHT('00' + CAST(@i AS VARCHAR(2)), 2), ' ', 
                             CHOOSE((@i % 5) + 1, 'Quispe Ramos', 'Huamán Torres', 'Mendoza Silva', 'Rojas Chávez', 'Salazar Paredes'));

        INSERT INTO Estudiante (CodigoAlumno, NombresApellidos, Grado, Seccion)
        VALUES (@Cod, @Nombre, '6.º Primaria', @Sec);

        SET @NotaArit = ROUND(9 + (ABS(CHECKSUM(NEWID())) % 110) / 10.0, 1);
        SET @NotaAlg  = ROUND(7 + (ABS(CHECKSUM(NEWID())) % 115) / 10.0, 1);
        SET @NotaGeom = ROUND(8 + (ABS(CHECKSUM(NEWID())) % 110) / 10.0, 1);

        INSERT INTO EvaluacionMatematica (CodigoAlumno, NombreArea, AreaEvaluada, Nota)
        VALUES 
            (@Cod, 'Matemática', 'Aritmética', @NotaArit),
            (@Cod, 'Matemática', 'Álgebra',    @NotaAlg),
            (@Cod, 'Matemática', 'Geometría',  @NotaGeom);

        SET @i = @
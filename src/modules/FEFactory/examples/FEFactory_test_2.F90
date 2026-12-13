!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FEFactory picks the finite element type from a toml table

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE ExceptionHandler_Class, ONLY: e
USE FEFactoryUtility, ONLY: FEFactory
USE HexahedronH1LagrangeFE_Class, ONLY: HexahedronH1LagrangeFE_
USE Test_Method, ONLY: OK
USE TetrahedronH1DGLagrangeFE_Class, ONLY: TetrahedronH1DGLagrangeFE_
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
USE TriangleH1HierarchicalFE_Class, ONLY: TriangleH1HierarchicalFE_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names from the table
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  TYPE(toml_table) :: table
  LOGICAL :: isok
  CALL set_value(table, "baseContinuity", "H1")
  CALL set_value(table, "baseInterpolation", "Hierarchical")
  fe => FEFactory(elemType=TypeElemNameOpt%triangle, table=table)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (TriangleH1HierarchicalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "triangle H1 hierarchical")
  DEALLOCATE (fe)
END BLOCK

! Test 2: the key brokenSpace selects the DG element
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  TYPE(toml_table) :: table
  LOGICAL :: isok
  CALL set_value(table, "baseContinuity", "H1")
  CALL set_value(table, "baseInterpolation", "Lagrange")
  CALL set_value(table, "brokenSpace", .TRUE.)
  fe => FEFactory(elemType=TypeElemNameOpt%tetrahedron, table=table)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (TetrahedronH1DGLagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "tetrahedron H1 DG Lagrange")
  DEALLOCATE (fe)
END BLOCK

! Test 3: an empty table gives the default, H1 Lagrange
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  TYPE(toml_table) :: table
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%hexahedron, table=table)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (HexahedronH1LagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "hexahedron H1 Lagrange by default")
  DEALLOCATE (fe)
END BLOCK

END PROGRAM main

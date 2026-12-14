!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FEFactory picks the finite element type from its arguments

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE ExceptionHandler_Class, ONLY: e
USE FEFactoryUtility, ONLY: FEFactory
USE LineH1DGLagrangeFE_Class, ONLY: LineH1DGLagrangeFE_
USE LineH1HierarchicalFE_Class, ONLY: LineH1HierarchicalFE_
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
USE QuadrangleH1DGHierarchicalFE_Class, ONLY: QuadrangleH1DGHierarchicalFE_
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: line, H1, Lagrange
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%line, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (LineH1LagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "line H1 Lagrange")
  DEALLOCATE (fe)
END BLOCK

! Test 2: line, H1, Lagrange in a broken space gives the DG element
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%line, baseContinuity="H1", &
                  baseInterpolation="Lagrange", isBrokenSpace=math%yes)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (LineH1DGLagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "line H1 DG Lagrange")
  DEALLOCATE (fe)
END BLOCK

! Test 3: names are case insensitive; Hierarchy and Heirarchical work
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%line, baseContinuity="h1", &
                  baseInterpolation="heirarchical")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (LineH1HierarchicalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "line H1 hierarchical")
  DEALLOCATE (fe)
END BLOCK

! Test 4: triangle, H1, Lagrange
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%triangle, baseContinuity="H1", &
                  baseInterpolation="Lagrange")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (TriangleH1LagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "triangle H1 Lagrange")
  DEALLOCATE (fe)
END BLOCK

! Test 5: quadrangle, H1, hierarchical, broken space
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  LOGICAL :: isok
  fe => FEFactory(elemType=TypeElemNameOpt%quadrangle, &
                  baseContinuity="H1", baseInterpolation="Hierarchy", &
                  isBrokenSpace=math%yes)
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (QuadrangleH1DGHierarchicalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "quadrangle H1 DG hierarchical")
  DEALLOCATE (fe)
END BLOCK

END PROGRAM main

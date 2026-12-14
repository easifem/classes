!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: OneDimFEFactory picks the 1D element from the interpolation name

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE OneDimOrthogonalFE_Class, ONLY: OneDimOrthogonalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  LOGICAL :: isok
  fe => OneDimFEFactory(baseContinuity="H1", &
                        baseInterpolation="LagrangeInterpolation")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (OneDimLagrangeFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "Lagrange")
  DEALLOCATE (fe)
END BLOCK

! Test 2: Hierarchy, in lower case
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  LOGICAL :: isok
  fe => OneDimFEFactory(baseContinuity="H1", baseInterpolation="hierarchy")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (OneDimHierarchicalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "hierarchical")
  DEALLOCATE (fe)
END BLOCK

! Test 3: Orthogonal
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  LOGICAL :: isok
  fe => OneDimFEFactory(baseContinuity="H1", &
                        baseInterpolation="Orthogonal")
  isok = .FALSE.
  SELECT TYPE (fe)
  TYPE IS (OneDimOrthogonalFE_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "orthogonal")
  DEALLOCATE (fe)
END BLOCK

END PROGRAM main

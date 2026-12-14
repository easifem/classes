!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FluidMaterialFactory allocates a FluidMaterial_

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE MaterialFactory, ONLY: FluidMaterialFactory
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name FluidMaterial gives a FluidMaterial_
BLOCK
  CLASS(FluidMaterial_), POINTER :: mat
  mat => FluidMaterialFactory("FluidMaterial")
  CALL OK(ASSOCIATED(mat), "FluidMaterial: associated")
  CALL OK(IsFluid(mat), "FluidMaterial: dynamic type")
  DEALLOCATE (mat)
END BLOCK

! Test 2: the name is not case-sensitive
BLOCK
  CLASS(FluidMaterial_), POINTER :: mat
  mat => FluidMaterialFactory("fluidmaterial")
  CALL OK(IsFluid(mat), "lower case name: dynamic type")
  DEALLOCATE (mat)
END BLOCK

CONTAINS

! Returns true if the dynamic type is FluidMaterial_
FUNCTION IsFluid(obj) RESULT(ans)
  CLASS(FluidMaterial_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (FluidMaterial_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsFluid

END PROGRAM main

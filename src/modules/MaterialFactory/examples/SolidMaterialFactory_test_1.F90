!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SolidMaterialFactory allocates a SolidMaterial_

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialFactory, ONLY: SolidMaterialFactory
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name SolidMaterial gives a SolidMaterial_
BLOCK
  CLASS(SolidMaterial_), POINTER :: mat
  mat => SolidMaterialFactory("SolidMaterial")
  CALL OK(ASSOCIATED(mat), "SolidMaterial: associated")
  CALL OK(IsSolid(mat), "SolidMaterial: dynamic type")
  DEALLOCATE (mat)
END BLOCK

! Test 2: the short name Solid gives the same type
BLOCK
  CLASS(SolidMaterial_), POINTER :: mat
  mat => SolidMaterialFactory("Solid")
  CALL OK(IsSolid(mat), "Solid: dynamic type")
  DEALLOCATE (mat)
END BLOCK

! Test 3: the name is not case-sensitive
BLOCK
  CLASS(SolidMaterial_), POINTER :: mat
  mat => SolidMaterialFactory("solidmaterial")
  CALL OK(IsSolid(mat), "lower case name: dynamic type")
  DEALLOCATE (mat)
END BLOCK

CONTAINS

! Returns true if the dynamic type is SolidMaterial_
FUNCTION IsSolid(obj) RESULT(ans)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (SolidMaterial_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsSolid

END PROGRAM main

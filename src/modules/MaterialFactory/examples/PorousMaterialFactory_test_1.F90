!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: PorousMaterialFactory allocates a PorousMaterial_

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialFactory, ONLY: PorousMaterialFactory
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name PorousMaterial gives a PorousMaterial_
BLOCK
  CLASS(PorousMaterial_), POINTER :: mat
  mat => PorousMaterialFactory("PorousMaterial")
  CALL OK(ASSOCIATED(mat), "PorousMaterial: associated")
  CALL OK(IsPorous(mat), "PorousMaterial: dynamic type")
  DEALLOCATE (mat)
END BLOCK

! Test 2: the name is not case-sensitive
BLOCK
  CLASS(PorousMaterial_), POINTER :: mat
  mat => PorousMaterialFactory("POROUSMATERIAL")
  CALL OK(IsPorous(mat), "upper case name: dynamic type")
  DEALLOCATE (mat)
END BLOCK

CONTAINS

! Returns true if the dynamic type is PorousMaterial_
FUNCTION IsPorous(obj) RESULT(ans)
  CLASS(PorousMaterial_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (PorousMaterial_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsPorous

END PROGRAM main

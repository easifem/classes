!> author: Shion Shimizu
! date: 2026-12-18
! summary: StfemAlgorithm2Factory with names shorter than three characters
!
! The factory compares the first three characters of the name. A shorter
! name, also an empty one, must not be read past its end. It is padded
! with blanks, so it is an unknown name and gives UStfemAlgorithm2_.
! The library is built with bounds checks in Debug, so a read past the
! end stops this program.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE StfemAlgorithm2FactoryUtility, ONLY: StfemAlgorithm2Factory
USE Test_Method, ONLY: OK
USE UStfemAlgorithm2_Class, ONLY: UStfemAlgorithm2_
IMPLICIT NONE

CHARACTER(2), PARAMETER :: names(3) = ["  ", "U ", "VS"]
INTEGER(I4B), PARAMETER :: lens(3) = [0, 1, 2]
CLASS(AbstractStfemAlgorithm2_), POINTER :: obj
INTEGER(I4B) :: ii
LOGICAL :: isU

CALL e%SetQuietMode(math%yes)

! Test 1: names of length 0, 1 and 2 give UStfemAlgorithm2_
DO ii = 1, SIZE(names)
  obj => NULL()
  obj => StfemAlgorithm2Factory(name=names(ii) (1:lens(ii)))
  CALL OK(ASSOCIATED(obj), "name '"//names(ii) (1:lens(ii))// &
          "': associated")

  isU = .FALSE.
  IF (ASSOCIATED(obj)) THEN
    SELECT TYPE (obj)
    TYPE IS (UStfemAlgorithm2_)
      isU = .TRUE.
    END SELECT
    DEALLOCATE (obj)
  END IF
  CALL OK(isU, "name '"//names(ii) (1:lens(ii))//"': UStfemAlgorithm2_")
END DO

END PROGRAM main

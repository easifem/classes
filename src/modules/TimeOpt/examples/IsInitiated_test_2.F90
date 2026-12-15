!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing IsInitiated of TimeOpt class on a read-only object
!
! IsInitiated only reads the object, so it can be called on an
! INTENT(IN) argument.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(TimeOpt_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

! Test 1: a new object passed as INTENT(IN)
BLOCK
  CALL OK(.NOT. ReadFlag(obj), "INTENT(IN) new object")
END BLOCK

! Test 2: an initiated object passed as INTENT(IN)
BLOCK
  CALL obj%ImportFromToml(table=table)
  CALL OK(ReadFlag(obj), "INTENT(IN) after ImportFromToml")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

FUNCTION ReadFlag(opt) RESULT(ans)
  TYPE(TimeOpt_), INTENT(IN) :: opt
  !! time option object
  LOGICAL(LGT) :: ans
  !! initiation flag of opt

  ans = opt%IsInitiated()
END FUNCTION ReadFlag

END PROGRAM main

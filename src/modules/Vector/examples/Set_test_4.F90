!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set with a triplet raises an error for a wrong VALUE size
!
! A Vector_ with one scalar variable and 6 nodes holds 1, 2, ..., 6.
! The program does not stop on errors, so it can count them.
!
! The tests check, in a debug build, that Set(istart, iend, stride,
! value(:)) (vec_set6):
!
! - raises one error if SIZE(value) is smaller or larger than the
!   number of selected entries, and leaves the vector unchanged,
! - raises one error if istart is below 1,
! - raises no error for a correct call.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
REAL(DFP) :: expected(6)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[6_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)
expected = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
CALL obj%Set(VALUE=expected)

! Test 1: range 2:6:2 has 3 entries, VALUE has 2
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL e%InitCounter()
  CALL obj%Set(istart=2, iend=6, stride=2, VALUE=[10.0_DFP, 20.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Set6: VALUE too short")
  val = obj%Get()
  CALL OK(ALL(val .EQ. expected), "Set6: VALUE too short, unchanged")
END BLOCK

! Test 2: range 2:6:2 has 3 entries, VALUE has 4
BLOCK
  CALL e%InitCounter()
  CALL obj%Set(istart=2, iend=6, stride=2, &
               VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Set6: VALUE too long")
END BLOCK

! Test 3: istart = 0
BLOCK
  CALL e%InitCounter()
  CALL obj%Set(istart=0, iend=4, stride=2, &
               VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Set6: istart < 1")
END BLOCK

! Test 4: a correct call raises no error
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL e%InitCounter()
  CALL obj%Set(istart=2, iend=6, stride=2, &
               VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 0, "Set6: correct call")
  val = obj%Get()
  CALL OK(ALL(val .EQ. [1.0_DFP, 10.0_DFP, 3.0_DFP, 20.0_DFP, &
                        5.0_DFP, 30.0_DFP]), "Set6: correct values")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main

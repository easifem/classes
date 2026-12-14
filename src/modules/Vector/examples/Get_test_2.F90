!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get raises an error for an index out of bound
!
! A Vector_ with one scalar variable and 4 nodes holds 1, 2, 3, 4.
! The program does not stop on errors, so it can count them.
!
! The tests check, in a debug build, that each Get raises one error for:
!
! - nodenum above tSize and below 1 (vec_get1),
! - a list with an entry below 1 or above tSize (vec_get3),
! - istart below 1 and iend above tSize (vec_get4),
! - a vector that is not initiated (vec_get2).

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
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[4_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)
CALL obj%Set(VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])

! Test 1: vec_get1 with nodenum = 5 > tSize
BLOCK
  REAL(DFP) :: val
  CALL e%InitCounter()
  val = obj%Get(nodenum=5)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get1: nodenum > tSize")
END BLOCK

! Test 2: vec_get1 with nodenum = 0
BLOCK
  REAL(DFP) :: val
  CALL e%InitCounter()
  val = obj%Get(nodenum=0)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get1: nodenum < 1")
END BLOCK

! Test 3: vec_get3 with an entry below 1 and one above tSize
BLOCK
  REAL(DFP) :: val(2)
  CALL e%InitCounter()
  val = obj%Get(nodenum=[0, 2])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get3: nodenum < 1")
  CALL e%InitCounter()
  val = obj%Get(nodenum=[2, 5])
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get3: nodenum > tSize")
END BLOCK

! Test 4: vec_get4 with istart = 0 and with iend = 5
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL e%InitCounter()
  val = obj%Get(istart=0, iend=4, stride=1)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get4: istart < 1")
  CALL e%InitCounter()
  val = obj%Get(istart=2, iend=5, stride=1)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get4: iend > tSize")
END BLOCK

! Test 5: an index in bound raises no error
BLOCK
  REAL(DFP) :: val
  CALL e%InitCounter()
  val = obj%Get(nodenum=4)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 0, "Get1: in bound")
  CALL OK(val .EQ. 4.0_DFP, "Get1: in bound value")
END BLOCK

CALL obj%DEALLOCATE()

! Test 6: vec_get2 on a vector that is not initiated
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL e%InitCounter()
  val = obj%Get()
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Get2: not initiated")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main

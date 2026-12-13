!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get one entry, all entries, a list or a triplet
!
! A Vector_ with one scalar variable and 6 nodes holds 1, 2, ..., 6.
!
! The tests check:
!
! - Get(nodenum) returns one entry (vec_get1),
! - Get() returns all entries (vec_get2),
! - Get(nodenum(:)) returns the listed entries in order (vec_get3),
! - Get(istart, iend, stride) returns istart:iend:stride (vec_get4).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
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
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[6_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)
expected = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
CALL obj%Set(VALUE=expected)

! Test 1: vec_get1
BLOCK
  CALL OK(obj%Get(nodenum=4) .EQ. 4.0_DFP, "Get1: entry 4")
END BLOCK

! Test 2: vec_get2
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  val = obj%Get()
  CALL OK(SIZE(val) .EQ. 6, "Get2: size")
  CALL OK(ALL(val .EQ. expected), "Get2: values")
END BLOCK

! Test 3: vec_get3 keeps the order of nodenum
BLOCK
  REAL(DFP) :: val(3)
  val = obj%Get(nodenum=[5, 1, 3])
  CALL OK(ALL(val .EQ. [5.0_DFP, 1.0_DFP, 3.0_DFP]), "Get3: [5,1,3]")
END BLOCK

! Test 4: vec_get4
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  val = obj%Get(istart=2, iend=6, stride=2)
  CALL OK(SIZE(val) .EQ. 3, "Get4: size")
  CALL OK(ALL(val .EQ. [2.0_DFP, 4.0_DFP, 6.0_DFP]), "Get4: 2:6:2")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set one entry, all entries, or the whole vector
!
! A Vector_ with one scalar variable and 5 nodes is used.
!
! The tests check:
!
! - Set(nodenum, value) changes one entry (vec_set1),
! - Set(value) with a scalar fills every entry (vec_set2),
! - Set(value) with an array copies the array (vec_set3).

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
REAL(DFP), ALLOCATABLE :: val(:)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[5_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)

! Test 1: vec_set1 changes only entry 3
BLOCK
  CALL obj%Set(nodenum=3, VALUE=7.0_DFP)
  val = obj%Get()
  CALL OK(val(3) .EQ. 7.0_DFP, "Set1: entry 3 = 7")
  CALL OK(COUNT(val .EQ. 0.0_DFP) .EQ. 4, "Set1: other entries stay 0")
END BLOCK

! Test 2: vec_set2 gives every entry the same value
BLOCK
  CALL obj%Set(VALUE=2.5_DFP)
  val = obj%Get()
  CALL OK(ALL(val .EQ. 2.5_DFP), "Set2: all entries = 2.5")
END BLOCK

! Test 3: vec_set3 copies a whole array
BLOCK
  REAL(DFP) :: expected(5)
  expected = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL obj%Set(VALUE=expected)
  val = obj%Get()
  CALL OK(ALL(val .EQ. expected), "Set3: vector = [1,2,3,4,5]")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main

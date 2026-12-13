!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set selected entries by index list or by triplet
!
! A Vector_ with one scalar variable and 6 nodes is used.
!
! The tests check:
!
! - Set(nodenum(:), value(:)) sets the listed entries (vec_set4),
! - Set(istart, iend, stride, value) with a scalar sets the entries
!   istart:iend:stride (vec_set5),
! - Set(istart, iend, stride, value(:)) copies an array to these
!   entries (vec_set6).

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
ierr = param%Set(key="tNodes", VALUE=[6_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)

! Test 1: vec_set4 sets entries 2 and 5
BLOCK
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(nodenum=[2, 5], VALUE=[20.0_DFP, 50.0_DFP])
  val = obj%Get()
  CALL OK(ALL(val .EQ. [0.0_DFP, 20.0_DFP, 0.0_DFP, 0.0_DFP, &
                        50.0_DFP, 0.0_DFP]), "Set4: entries 2 and 5")
END BLOCK

! Test 2: vec_set5 sets entries 1, 3, 5 to one value
BLOCK
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(istart=1, iend=5, stride=2, VALUE=9.0_DFP)
  val = obj%Get()
  CALL OK(ALL(val .EQ. [9.0_DFP, 0.0_DFP, 9.0_DFP, 0.0_DFP, &
                        9.0_DFP, 0.0_DFP]), "Set5: entries 1:5:2 = 9")
END BLOCK

! Test 3: vec_set6 copies an array to entries 2, 4, 6
BLOCK
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(istart=2, iend=6, stride=2, &
               VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  val = obj%Get()
  CALL OK(ALL(val .EQ. [0.0_DFP, 1.0_DFP, 0.0_DFP, 2.0_DFP, &
                        0.0_DFP, 3.0_DFP]), "Set6: entries 2:6:2")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main

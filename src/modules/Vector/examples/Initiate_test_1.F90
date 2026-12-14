!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a Vector_ from a parameter list
!
! The parameter list holds the essential keys `tNodes` and `names`.
! The optional key `spaceCompo` gives the number of space components.
!
! The tests check that Initiate:
!
! - sets isInitiated and tSize for one scalar variable,
! - fills the vector with zeros,
! - multiplies tSize by spaceCompo for a vector variable,
! - can be called again on an initiated object.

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

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()

! Test 1: one scalar variable with 4 nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL MakeParam(plist=param, tNodes=4, names="U", spaceCompo=1)
  CALL obj%Initiate(param)
  CALL OK(obj%isInitiated, "Initiate: isInitiated")
  CALL OK(obj%tSize .EQ. 4, "Initiate: tSize = 4")
  val = obj%Get()
  CALL OK(SIZE(val) .EQ. 4, "Initiate: SIZE(Get()) = 4")
  CALL OK(ALL(val .EQ. 0.0_DFP), "Initiate: values are zero")
  CALL param%DEALLOCATE()
END BLOCK

! Test 2: initiate again, one variable with 2 space components
BLOCK
  CALL MakeParam(plist=param, tNodes=3, names="V", spaceCompo=2)
  CALL obj%Initiate(param)
  CALL OK(obj%tSize .EQ. 6, "Initiate: tSize = tNodes * spaceCompo")
  CALL param%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
CALL FPL_Finalize()

CONTAINS

! Fills param with the keys read by Vector_%Initiate
SUBROUTINE MakeParam(plist, tNodes, names, spaceCompo)
  TYPE(ParameterList_), INTENT(INOUT) :: plist
  INTEGER(I4B), INTENT(IN) :: tNodes
  CHARACTER(*), INTENT(IN) :: names
  INTEGER(I4B), INTENT(IN) :: spaceCompo
  INTEGER(I4B) :: ierr

  CALL plist%Initiate()
  ierr = plist%Set(key="tNodes", VALUE=[tNodes])
  ierr = plist%Set(key="names", VALUE=names)
  ierr = plist%Set(key="spaceCompo", VALUE=[spaceCompo])
END SUBROUTINE MakeParam

END PROGRAM main

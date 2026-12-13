!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display of MeshFacetData before and after Initiate

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MeshFacetData_Class, ONLY: MeshFacetData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MeshFacetData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Display works on an empty object
BLOCK
  CALL obj%Display("empty MeshFacetData:")
  CALL OK(.TRUE., "Display of empty object returns")
END BLOCK

! Test 2: Display works on an initiated object with data
BLOCK
  CALL obj%Initiate(n=2)
  obj%masterMesh = 1
  obj%slaveMesh = 2
  obj%masterCellNumber = [10, 11]
  obj%slaveCellNumber = [20, 21]
  obj%masterLocalFacetID = [1, 2]
  obj%slaveLocalFacetID = [3, 1]
  CALL obj%Display("initiated MeshFacetData:")
  CALL OK(.TRUE., "Display of initiated object returns")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

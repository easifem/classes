!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate, IsInitiated, Size and Deallocate of MeshFacetData

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshFacetData_Class, ONLY: MeshFacetData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MeshFacetData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated and has size zero
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object: not initiated")
  CALL OK(obj%SIZE() .EQ. 0, "new object: size is 0")
END BLOCK

! Test 2: Initiate allocates four arrays of size n, filled with zero
BLOCK
  INTEGER(I4B), PARAMETER :: n = 5
  CALL obj%Initiate(n=n)
  CALL OK(obj%IsInitiated(), "Initiate: initiated")
  CALL OK(obj%SIZE() .EQ. n, "Initiate: size is n")
  CALL OK(SIZE(obj%masterCellNumber) .EQ. n, "masterCellNumber size")
  CALL OK(SIZE(obj%slaveCellNumber) .EQ. n, "slaveCellNumber size")
  CALL OK(SIZE(obj%masterLocalFacetID) .EQ. n, "masterLocalFacetID size")
  CALL OK(SIZE(obj%slaveLocalFacetID) .EQ. n, "slaveLocalFacetID size")
  CALL OK(ALL(obj%masterCellNumber .EQ. 0), "masterCellNumber is zero")
  CALL OK(ALL(obj%slaveLocalFacetID .EQ. 0), "slaveLocalFacetID is zero")
END BLOCK

! Test 3: a second Initiate resizes the arrays and zeros them
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  obj%masterCellNumber = 7
  CALL obj%Initiate(n=n)
  CALL OK(obj%SIZE() .EQ. n, "re-Initiate: size is n")
  CALL OK(ALL(obj%masterCellNumber .EQ. 0), &
          "re-Initiate: masterCellNumber is zero")
END BLOCK

! Test 4: Initiate with n=0 gives an initiated object of size zero
BLOCK
  CALL obj%Initiate(n=0)
  CALL OK(obj%IsInitiated(), "Initiate(n=0): initiated")
  CALL OK(obj%SIZE() .EQ. 0, "Initiate(n=0): size is 0")
END BLOCK

! Test 5: Deallocate frees all arrays
BLOCK
  CALL obj%Initiate(n=4)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not initiated")
  CALL OK(obj%SIZE() .EQ. 0, "Deallocate: size is 0")
  CALL OK(.NOT. ALLOCATED(obj%slaveCellNumber), &
          "Deallocate: slaveCellNumber freed")
  CALL OK(.NOT. ALLOCATED(obj%masterLocalFacetID), &
          "Deallocate: masterLocalFacetID freed")
  CALL OK(.NOT. ALLOCATED(obj%slaveLocalFacetID), &
          "Deallocate: slaveLocalFacetID freed")
END BLOCK

! Test 6: Initiate keeps the mesh numbers, Deallocate sets them to zero
BLOCK
  obj%masterMesh = 3
  obj%slaveMesh = 4
  CALL obj%Initiate(n=2)
  CALL OK(obj%masterMesh .EQ. 3, "Initiate: masterMesh is kept")
  CALL OK(obj%slaveMesh .EQ. 4, "Initiate: slaveMesh is kept")
  CALL obj%DEALLOCATE()
  CALL OK(obj%masterMesh .EQ. 0, "Deallocate: masterMesh is zero")
  CALL OK(obj%slaveMesh .EQ. 0, "Deallocate: slaveMesh is zero")
END BLOCK

END PROGRAM main

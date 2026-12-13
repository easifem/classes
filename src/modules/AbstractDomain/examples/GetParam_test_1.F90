!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the parameters of the domain
!
! Each present argument of GetParam returns the parameter of the same
! name. tElements is computed from the meshes. nodeCoord gets the
! coordinates of all nodes.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes (1 to 9), four Quadrangle4, eight Line2 and four Point
! elements (1 to 16), one surface, four curve and four point
! entities.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: nsd, number of nodes, elements and entities
BLOCK
  INTEGER(I4B) :: nsd, tNodes, tElements(0:3), tEntities(0:3)
  LOGICAL(LGT) :: isInitiated
  CALL obj%GetParam(isInitiated=isInitiated, nsd=nsd, tNodes=tNodes, &
                    tElements=tElements, tEntities=tEntities)
  CALL OK(isInitiated, "isInitiated")
  CALL OK(nsd .EQ. 2_I4B .AND. tNodes .EQ. 9_I4B, "nsd and tNodes")
  CALL OK(ALL(tElements .EQ. [4, 8, 4, 0]), "tElements")
  CALL OK(ALL(tEntities .EQ. [4, 4, 1, 0]), "tEntities")
END BLOCK

! Test 2: node and element numbers
BLOCK
  INTEGER(I4B) :: minNptrs, maxNptrs, minElemNum, maxElemNum
  LOGICAL(LGT) :: isNodeNumberSparse
  CALL obj%GetParam(minNptrs=minNptrs, maxNptrs=maxNptrs, &
                    minElemNum=minElemNum, maxElemNum=maxElemNum, &
                    isNodeNumberSparse=isNodeNumberSparse)
  CALL OK(minNptrs .EQ. 1_I4B .AND. maxNptrs .EQ. 9_I4B, "nptrs")
  CALL OK(minElemNum .EQ. 1_I4B .AND. maxElemNum .EQ. 16_I4B, &
          "element numbers")
  CALL OK(.NOT. isNodeNumberSparse, "isNodeNumberSparse")
END BLOCK

! Test 3: node coordinates
BLOCK
  REAL(DFP) :: buf(3, 20)
  buf = 0.0_DFP
  CALL obj%GetParam(nodeCoord=buf)
  CALL OK(ALL(ABS(buf(1:2, 9) - 0.5_DFP) .LT. tol), "nodeCoord")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

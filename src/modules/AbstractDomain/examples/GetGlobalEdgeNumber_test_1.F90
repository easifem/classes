!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the global edge and face numbers of a local edge or face
!
! GetGlobalEdgeNumber needs the edge connectivity of the mesh of
! dimension nsd. Two neighbouring elements share the global number of
! their common edge.
!
! The mesh very_small_quad4_mesh.h5 is the unit square. Elements 13
! [1, 5, 9, 7] and 14 [7, 9, 6, 3] share the edge [7, 9]. The local
! edges of a Quadrangle are [1, 2], [4, 3], [1, 4] and [2, 3], so
! [7, 9] is local edge 2 of element 13 and local edge 1 of element 14.
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: GetGlobalFaceNumber of a 2D element
BLOCK
  CALL OK(obj%GetGlobalFaceNumber(globalElement=13_I4B, &
                                  localFaceNumber=1_I4B) .EQ. 1_I4B, &
          "GetGlobalFaceNumber")
END BLOCK

! Test 2: the shared edge of elements 13 and 14
BLOCK
  CLASS(AbstractMesh_), POINTER :: mesh
  INTEGER(I4B) :: edge13, edge14
  mesh => obj%GetMeshPointer()
  CALL mesh%InitiateEdgeConnectivity()
  edge13 = obj%GetGlobalEdgeNumber(globalElement=13_I4B, &
                                   localEdgeNumber=2_I4B)
  edge14 = obj%GetGlobalEdgeNumber(globalElement=14_I4B, &
                                   localEdgeNumber=1_I4B)
  CALL OK(edge13 .EQ. edge14, "shared edge [7, 9]")
  CALL OK(edge13 .GT. 0_I4B, "edge number is positive")
  mesh => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find an edge of a boundary element of a mesh
!
! FindEdge checks if edgeCon (the nodes of an edge, in any order) is an
! edge of an element and returns its local edge number. With
! onlyBoundaryElement=.TRUE. it searches the element only if it is a
! boundary element; it then initiates the boundary data if needed.
!
! The mesh small_hexa8_mesh.h5 is the unit cube cut into two
! Hexahedron8 elements, 35 = [1,9,10,3,5,11,12,7] and
! 36 = [9,2,4,10,11,6,8,12]. Both lie on the domain boundary. Edge
! [9,10] is local edge 4 of element 35.
!
! Expected to fail: Test 1, FindEdge with onlyBoundaryElement=.TRUE.
! skips elements of type DOMAIN_BOUNDARY_ELEMENT.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEMesh_Class, ONLY: FEMesh_
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = &
    "./meshdata/small_hexa8_mesh.h5"
  TYPE(FEMesh_) :: obj
  TYPE(HDF5File_) :: meshfile

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, DIM=3)

  ! Test 1: edge 9-10 of the boundary element 35
  BLOCK
    LOGICAL(LGT) :: isEdge
    INTEGER(I4B) :: iedge
    CALL obj%FindEdge(globalElement=35_I4B, edgeCon=[10, 9], &
                      isEdge=isEdge, localEdgeNumber=iedge, &
                      onlyBoundaryElement=.TRUE._LGT)
    CALL OK(obj%isDomainBoundaryElement(35_I4B), &
            "element 35 is a domain boundary element")
    CALL OK(isEdge, "FindEdge: found")
    CALL OK(iedge .EQ. 4_I4B, "FindEdge: local edge 4")
  END BLOCK

  ! Test 2: FindFace finds face 9-10-12-11 of the same element
  BLOCK
    LOGICAL(LGT) :: isFace
    INTEGER(I4B) :: iface
    CALL obj%FindFace(globalElement=35_I4B, faceCon=[9, 10, 12, 11], &
                      isFace=isFace, localFaceNumber=iface, &
                      onlyBoundaryElement=.TRUE._LGT)
    CALL OK(isFace .AND. iface .EQ. 4_I4B, "FindFace: local face 4")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Faces of a mesh of prisms
!
! A prism has triangle and quadrangle faces. Faces 1 and 5 are the
! triangles, faces 2 to 4 the quadrangles. A triangle face shared by two
! prisms must have one global face number.
!
! The mesh two_prisms.msh.txt has two Prism6 elements. Element 101 =
! [4, 5, 6, 7, 8, 9] lies on top of 102 = [1, 2, 3, 4, 5, 6]. They share
! the triangle [4, 5, 6], which is face 1 of 101 and face 5 of 102. So
! the mesh has 5 + 5 - 1 = 9 faces and 9 + 9 - 3 = 15 edges.
!
! The orientation of a triangle face has two entries, the rotation and the
! sign. The third entry is only for quadrangle faces, so it must be zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "InitiateFaceConnectivity_test_1.h5"
TYPE(FEMesh_) :: obj
TYPE(HDF5File_) :: meshfile
TYPE(ElemData_), POINTER :: elem
INTEGER(I4B) :: ii, jj, upper(5), lower(5)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeFile("./meshdata/two_prisms.msh.txt", h5Name, meshfile)
CALL obj%Initiate(hdf5=meshfile, DIM=3_I4B)
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

CALL obj%InitiateFaceConnectivity()

DO ii = 1, 5
  upper(ii) = obj%GetGlobalFaceNumber(globalElement=101_I4B, &
                                      localFaceNumber=ii)
  lower(ii) = obj%GetGlobalFaceNumber(globalElement=102_I4B, &
                                      localFaceNumber=ii)
END DO

! Test 1: number of faces
CALL OK(obj%GetTotalFaces() .EQ. 9_I4B, "total faces")

! Test 2: the shared triangle has one number
CALL OK(upper(1) .EQ. lower(5), "shared triangle face")

! Test 3: no other face is shared
CALL OK(COUNT([((upper(ii) .EQ. lower(jj), ii=1, 5), jj=1, 5)]) .EQ. 1, &
        "only one shared face")

! Test 4: number of edges
CALL obj%InitiateEdgeConnectivity()
CALL OK(obj%GetTotalEdges() .EQ. 15_I4B, "total edges")

! Test 5: third entry of the face orientation
DO ii = 101, 102
  elem => obj%GetElemDataPointer(globalElement=ii)
  CALL OK(ALL(elem%faceOrient(3, [1, 5]) .EQ. 0), &
          "faceOrient(3) of the triangle faces")
  CALL OK(ALL(ABS(elem%faceOrient(3, 2:4)) .EQ. 1), &
          "faceOrient(3) of the quadrangle faces")
END DO
NULLIFY (elem)

CALL obj%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                  MakeFile
!----------------------------------------------------------------------------

! Read a Gmsh text mesh and write it to an HDF5 file, left open.

SUBROUTINE MakeFile(mshName, h5Name, meshfile)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
END SUBROUTINE MakeFile

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main

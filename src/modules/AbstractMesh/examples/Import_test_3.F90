!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Bounding box and bounding entities of several entities
!
! A mesh read from several entities has the bounding box of all of them.
! Its bounding entities are those that bound only one of the entities.
!
! The mesh three_quads_three_surfaces.msh.txt is a row of three
! Quadrangle4 elements, each one in its own surface:
!
!   8 --7-- 7 --6-- 6 --5-- 5
!   8   S1  9   S3  10  S2  4
!   1 --1-- 2 --2-- 3 --3-- 4
!
! The corners are points and the sides are curves. The points 1 to 4
! have x = 0, 1, 2, 3 and y = 0, the points 5 to 8 have y = 1.
! Surface 1 has the curves [1, 9, 7, 8], surface 2 [10, -5, -4, -3] and
! surface 3 [9, -6, -10, -2]. So curve 9 is shared with the same sign
! and curve 10 with opposite signs.
!
! The mesh two_quads_sparse_curves.msh.txt has two surfaces and seven
! curves. The curve numbers are 1001 to 1006 and 2000, so they are much
! larger than the number of curves. The surfaces share curve 2000.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "Import_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEMesh_) :: obj
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeFile("./meshdata/three_quads_three_surfaces.msh.txt", h5Name, &
              meshfile)

! Test 1: all surfaces, the last one lies in the middle
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
CALL CheckBox([0.0_DFP, 3.0_DFP, 0.0_DFP, 1.0_DFP], "all surfaces")
CALL CheckEntities([1, -2, -3, -4, -5, -6, 7, 8], "all surfaces")
CALL obj%DEALLOCATE()

! Test 2: surfaces 1 and 3, they share curve 9 with the same sign
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B, entities=[1_I4B, 3_I4B])
CALL CheckBox([0.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP], "surfaces 1 and 3")
CALL CheckEntities([1, -2, -6, 7, 8, -10], "surfaces 1 and 3")
CALL obj%DEALLOCATE()

! Test 3: one surface keeps its own data
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B, entities=[2_I4B])
CALL CheckBox([2.0_DFP, 3.0_DFP, 0.0_DFP, 1.0_DFP], "surface 2")
CALL CheckEntities([-3, -4, -5, 10], "surface 2")
CALL obj%DEALLOCATE()

! Test 4: the points
CALL obj%Initiate(hdf5=meshfile, DIM=0_I4B)
CALL CheckBox([0.0_DFP, 3.0_DFP, 0.0_DFP, 1.0_DFP], "points")
CALL obj%DEALLOCATE()

CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

! Test 5: the curve numbers have gaps
CALL MakeFile("./meshdata/two_quads_sparse_curves.msh.txt", h5Name, &
              meshfile)
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
CALL CheckBox([0.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP], "sparse curves")
CALL CheckEntities([1001, 1002, 1003, 1004, 1005, 1006], "sparse curves")
CALL obj%DEALLOCATE()

CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

CONTAINS

!----------------------------------------------------------------------------
!                                                                  CheckBox
!----------------------------------------------------------------------------

SUBROUTINE CheckBox(want, msg)
  REAL(DFP), INTENT(IN) :: want(4)
  !! expected minX, maxX, minY, maxY
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  REAL(DFP) :: found(4)

  CALL obj%GetParam(minX=found(1), maxX=found(2), minY=found(3), &
                    maxY=found(4))
  CALL OK(ALL(ABS(found - want) .LT. tol), msg//": bounding box")
END SUBROUTINE CheckBox

!----------------------------------------------------------------------------
!                                                             CheckEntities
!----------------------------------------------------------------------------

SUBROUTINE CheckEntities(want, msg)
  INTEGER(I4B), INTENT(IN) :: want(:)
  !! expected bounding entities
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  INTEGER(I4B), ALLOCATABLE :: found(:)

  found = obj%GetBoundingEntity()
  CALL OK(SIZE(found) .EQ. SIZE(want), msg//": number of entities")
  IF (SIZE(found) .EQ. SIZE(want)) THEN
    CALL OK(ALL(found .EQ. want), msg//": bounding entities")
  END IF
END SUBROUTINE CheckEntities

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

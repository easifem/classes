!> author: Shion Shimizu
! date: 2027-01-02
! summary: Points, curves and the surface of a square, read by dimension
!
! The mesh square_3x2.h5 is the unit square with two Quadrangle4
! elements in one surface. It has four points, four curves and one
! surface:
!
!   4 --3-- 3
!   |       |
!   4   S1  2
!   |       |
!   1 --1-- 2
!
! A point entity has no bounding entities, so the file has no dataset
! boundingEntity for it. Curve i goes from point i to point i + 1, so
! every point bounds two curves and the curves have no bounding entity.
! The surface has the curves [1, 2, 3, 4].
!
! Before #1995 the import of the points called realloc with size 0; a
! valgrind run of this test shows it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/square_3x2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: box(4) = [0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: obj
INTEGER(I4B), ALLOCATABLE :: none(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
ALLOCATE (none(0))

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()

! Test 1: all points, one element each
CALL obj%Initiate(hdf5=meshfile, DIM=0_I4B)
CALL Check(4_I4B, box, none, "points")
CALL obj%DEALLOCATE()

! Test 2: two of the points
CALL obj%Initiate(hdf5=meshfile, DIM=0_I4B, entities=[2_I4B, 3_I4B])
CALL Check(2_I4B, [1.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], none, &
           "points 2 and 3")
CALL obj%DEALLOCATE()

! Test 3: all curves, every point bounds two of them
CALL obj%Initiate(hdf5=meshfile, DIM=1_I4B)
CALL Check(6_I4B, box, none, "curves")
CALL obj%DEALLOCATE()

! Test 4: the surface
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
CALL Check(2_I4B, box, [1, 2, 3, 4], "surface")
CALL obj%DEALLOCATE()

CALL meshfile%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Check
!----------------------------------------------------------------------------

SUBROUTINE Check(telems, want, bounds, msg)
  INTEGER(I4B), INTENT(IN) :: telems
  !! expected number of elements
  REAL(DFP), INTENT(IN) :: want(4)
  !! expected minX, maxX, minY, maxY
  INTEGER(I4B), INTENT(IN) :: bounds(:)
  !! expected bounding entities
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  REAL(DFP) :: found(4)
  INTEGER(I4B), ALLOCATABLE :: entities(:)
  LOGICAL :: isok

  CALL OK(obj%GetTotalElements() .EQ. telems, msg//": number of elements")

  CALL obj%GetParam(minX=found(1), maxX=found(2), minY=found(3), &
                    maxY=found(4))
  CALL OK(ALL(ABS(found - want) .LT. tol), msg//": bounding box")

  entities = obj%GetBoundingEntity()
  isok = SIZE(entities) .EQ. SIZE(bounds)
  IF (isok) isok = ALL(entities .EQ. bounds)
  CALL OK(isok, msg//": bounding entities")
END SUBROUTINE Check

END PROGRAM main

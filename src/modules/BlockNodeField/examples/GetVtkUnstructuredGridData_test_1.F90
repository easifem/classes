!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: VTK unstructured grid of one variable of a block node field
!
! The input is u of ImportFromToml_test_1.toml, with two Quadrangle4
! cells. The grid of variable ivar uses the FEDOF of that variable. V has
! order 2, so each cell has 9 points. P has order 1, so each cell has 4
! points. The points are not shared between the cells.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
INTEGER(I4B), PARAMETER :: want(2) = [9, 4]
TYPE(FEDomain_) :: dom
TYPE(FEDOFPointer_), ALLOCATABLE :: fedof(:), geofedof(:)
TYPE(BlockNodeField_) :: u
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)
REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B) :: ivar, nn

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", fedof=fedof, geofedof=geofedof, &
                      dom=dom, filename=tomlFileName)

! Test 1: the grid of each variable
DO ivar = 1, 2
  CALL u%GetVtkUnstructuredGridData(points=points, &
                                    connectivity=connectivity, &
                                    offsets=offsets, types=types, &
                                    ivar=ivar)
  nn = want(ivar)
  CALL OK(ALL(SHAPE(points) .EQ. [3, 2 * nn]), "shape of points")
  CALL OK(SIZE(connectivity) .EQ. 2 * nn, "size of connectivity")
  CALL OK(ALL(offsets .EQ. [0, nn, 2 * nn]), "offsets")
  CALL OK(SIZE(types) .EQ. 2, "size of types")
  CALL OK(ABS(MAXVAL(points(1, :)) - 10.0_DFP) .LT. 1.0E-10_DFP .AND. &
          ABS(MINVAL(points(1, :))) .LT. 1.0E-10_DFP, &
          "points cover the domain")
END DO

DEALLOCATE (points, connectivity, offsets, types)
CALL u%DEALLOCATE()
CALL FreeFEDOF(fedof)
CALL FreeFEDOF(geofedof)
CALL dom%DEALLOCATE()

CONTAINS

! free the FEDOFs that ImportFromToml allocated
SUBROUTINE FreeFEDOF(obj)
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)

  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(obj)
    CALL obj(ii)%ptr%DEALLOCATE()
    DEALLOCATE (obj(ii)%ptr)
  END DO
  DEALLOCATE (obj)
END SUBROUTINE FreeFEDOF
END PROGRAM main

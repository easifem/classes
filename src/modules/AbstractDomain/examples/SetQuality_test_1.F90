!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Quality measures of the elements of a domain
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four quadrangles:
!
!   3 ---- 6 ---- 4
!   |      |      |
!   7 ---- 9 ---- 8
!   |      |      |
!   1 ---- 5 ---- 2
!
! Test 2 moves node 9 from (0.5, 0.5) to (0.75, 0.5). The two elements on the
! left then have the area 0.3125, the two on the right 0.1875. The shortest
! edge is 0.25, on the right. The longest edge is 0.75, on the left.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./meshdata/very_small_quad4_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
INTEGER(I4B), PARAMETER :: measures(2) = [QualityMeasure%area, &
                                          QualityMeasure%EdgeRatio]
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj
REAL(DFP), ALLOCATABLE :: xij(:, :)
REAL(DFP) :: qmax(2), qmin(2)

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: four squares, the default is the mesh of dimension nsd
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL OK(ALL(ABS(qmin - [0.25_DFP, 1.0_DFP]) .LT. tol), "squares: smallest")
CALL OK(ALL(ABS(qmax - [0.25_DFP, 1.0_DFP]) .LT. tol), "squares: largest")

! Test 2: node 9 is moved
CALL obj%GetNodeCoord(nodeCoord=xij)
xij(1, obj%GetLocalNodeNumber(globalNode=9_I4B)) = 0.75_DFP
CALL obj%SetNodeCoord(nodeCoord=xij)
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin, &
                    dim=2_I4B)
CALL OK(ABS(qmin(1) - 0.1875_DFP) .LT. tol, "moved: smallest area")
CALL OK(ABS(qmax(1) - 0.3125_DFP) .LT. tol, "moved: largest area")
! right: 0.25 / 0.5590, left: 0.5 / 0.75
CALL OK(ABS(qmin(2) - 0.25_DFP / SQRT(0.3125_DFP)) .LT. tol, &
        "moved: smallest edge ratio")
CALL OK(ABS(qmax(2) - 0.5_DFP / 0.75_DFP) .LT. tol, &
        "moved: largest edge ratio")

! Test 3: the curve mesh, a line has quality 1
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin, &
                    dim=1_I4B)
CALL OK(ALL(ABS(qmin - 1.0_DFP) + ABS(qmax - 1.0_DFP) .LT. tol), &
        "curve mesh: 1")

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
IF (ALLOCATED(xij)) DEALLOCATE (xij)

END PROGRAM main

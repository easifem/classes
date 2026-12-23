!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Quality measures of a mesh of quadrangles
!
! SetQuality returns the largest and the smallest value of each measure over
! the active elements. The mesh covers [0, 2] x [0, 1] with two unit squares.
! Only even node numbers are in use:
!
!    2 ---- 4 ---- 6
!    |  21  |  22  |
!   12 --- 10 ---- 8
!
! Test 2 moves the nodes 6 and 8 to x = 4, so element 22 is a rectangle of
! size 3 x 1: area 3, edge ratio 1 / 3, aspect ratio 3 * 8 / (4 * 3) = 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "SetQuality_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: measures(4) = &
                           [QualityMeasure%area, QualityMeasure%EdgeRatio, &
                            QualityMeasure%AspectRatio, &
                            QualityMeasure%AngleRatio]
TYPE(FEMesh_) :: obj
TYPE(ElemData_), POINTER :: elem
REAL(DFP) :: qmax(4), qmin(4)
#ifdef DEBUG_VER
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)
CALL ReadMesh("./meshdata/two_quads_sparse.msh.txt", dim=2_I4B)

! Test 1: two unit squares
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 1.0_DFP, 1.0_DFP, "squares: area")
CALL Check(2, 1.0_DFP, 1.0_DFP, "squares: edge ratio")
CALL Check(3, 1.0_DFP, 1.0_DFP, "squares: aspect ratio")
CALL Check(4, 1.0_DFP, 1.0_DFP, "squares: angle ratio")

! Test 2: a square and a rectangle, the routine uses the new coordinates
BLOCK
  REAL(DFP) :: xij(2, 2)
  xij(:, 1) = [4.0_DFP, 1.0_DFP]
  xij(:, 2) = [4.0_DFP, 0.0_DFP]
  CALL obj%SetNodeCoord(nodeCoord=xij, globalNode=[6_I4B, 8_I4B])
END BLOCK
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 1.0_DFP, 3.0_DFP, "rectangle: area")
CALL Check(2, 1.0_DFP / 3.0_DFP, 1.0_DFP, "rectangle: edge ratio")
CALL Check(3, 1.0_DFP, 2.0_DFP, "rectangle: aspect ratio")
CALL Check(4, 1.0_DFP, 1.0_DFP, "rectangle: angle ratio")

! Test 3: the square is not active
elem => obj%GetElemDataPointer(globalElement=21_I4B)
elem%isActive = math%no
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 3.0_DFP, 3.0_DFP, "inactive square: area")
CALL Check(3, 2.0_DFP, 2.0_DFP, "inactive square: aspect ratio")

! Test 4: no active elements
elem => obj%GetElemDataPointer(globalElement=22_I4B)
elem%isActive = math%no
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL OK(ALL(ABS(qmax) + ABS(qmin) .LT. tol), "no active elements: 0")

#ifdef DEBUG_VER
! Test 5: max_measures is too small. All elements are inactive, so nothing
! is written after the error.
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%SetQuality(measures=measures, max_measures=qmax(1:3), &
                    min_measures=qmin)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "small array: error")
CALL e%SetStopOnError(math%yes)
#endif

CALL obj%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                  ReadMesh
!----------------------------------------------------------------------------

! Read a Gmsh text mesh, write it to an HDF5 file and initiate obj from it.

SUBROUTINE ReadMesh(mshName, dim)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  INTEGER(I4B), INTENT(IN) :: dim
  !! dimension of the mesh

  TYPE(MSHFile_) :: source
  TYPE(HDF5File_) :: meshfile
  INTEGER :: unitno

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL obj%Initiate(hdf5=meshfile, dim=dim)
  CALL meshfile%DEALLOCATE()

  OPEN (NEWUNIT=unitno, FILE=h5Name, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE ReadMesh

!----------------------------------------------------------------------------
!                                                                     Check
!----------------------------------------------------------------------------

! Compare the smallest and largest value of measure ii.

SUBROUTINE Check(ii, small, large, msg)
  INTEGER(I4B), INTENT(IN) :: ii
  !! index of the measure
  REAL(DFP), INTENT(IN) :: small, large
  !! expected smallest and largest value
  CHARACTER(*), INTENT(IN) :: msg
  !! message

  CALL OK(ABS(qmin(ii) - small) .LT. tol .AND. &
          ABS(qmax(ii) - large) .LT. tol, msg)
END SUBROUTINE Check

END PROGRAM main

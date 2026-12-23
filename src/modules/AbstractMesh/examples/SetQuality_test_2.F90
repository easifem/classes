!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Quality measures of triangles, tetrahedra and prisms
!
! - two_tris: a right triangle with legs of length 1, and a triangle with
!   edges sqrt(13), sqrt(13), sqrt(2) and area 2.5.
! - two_tris_3d: the same triangles in the plane x = 0 of a 3D mesh. The
!   measures must be the same.
! - two_tetra4: the unit tetrahedron, and a regular tetrahedron with edge
!   sqrt(2) and volume 1 / 3.
! - two_prisms: two prisms of volume 1 / 2 and height 1 on the unit
!   triangle. RadiusRatio is not available for prisms, so it is 0.
!
! ScaledJacobian is not available for triangles. A debug build raises an
! error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "SetQuality_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: measures(3) = &
                           [QualityMeasure%area, QualityMeasure%EdgeRatio, &
                            QualityMeasure%RadiusRatio]
REAL(DFP), PARAMETER :: r2 = SQRT(2.0_DFP)
TYPE(FEMesh_) :: obj
REAL(DFP) :: qmax(3), qmin(3)
INTEGER(I4B) :: nsd
#ifdef DEBUG_VER
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)

! Test 1: triangles
CALL ReadMesh("./meshdata/two_tris.msh.txt", dim=2_I4B)
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 0.5_DFP, 2.5_DFP, "triangles: area")
CALL Check(2, SQRT(2.0_DFP / 13.0_DFP), 1.0_DFP / r2, &
           "triangles: edge ratio")
CALL CheckRadiusRatio("triangles: radius ratio")

#ifdef DEBUG_VER
! Test 2: ScaledJacobian of a triangle, one error for each element
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%SetQuality(measures=[QualityMeasure%ScaledJacobian], &
                    max_measures=qmax, min_measures=qmin)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, &
        "triangles: ScaledJacobian is an error")
CALL e%SetStopOnError(math%yes)
#endif

! Test 3: triangles in 3D
CALL ReadMesh("./meshdata/two_tris_3d.msh.txt", dim=2_I4B)
CALL obj%GetParam(nsd=nsd)
CALL OK(nsd .EQ. 3, "triangles in 3D: nsd")
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 0.5_DFP, 2.5_DFP, "triangles in 3D: area")
CALL Check(2, SQRT(2.0_DFP / 13.0_DFP), 1.0_DFP / r2, &
           "triangles in 3D: edge ratio")
CALL CheckRadiusRatio("triangles in 3D: radius ratio")

! Test 4: tetrahedra
CALL ReadMesh("./meshdata/two_tetra4.msh.txt", dim=3_I4B)
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 1.0_DFP / 6.0_DFP, 1.0_DFP / 3.0_DFP, "tetrahedra: volume")
CALL Check(2, 1.0_DFP / r2, 1.0_DFP, "tetrahedra: edge ratio")
CALL OK(ABS(qmax(3) - 1.0_DFP) .LT. tol .AND. qmin(3) .LT. 0.9_DFP, &
        "tetrahedra: radius ratio")

! Test 5: prisms
CALL ReadMesh("./meshdata/two_prisms.msh.txt", dim=3_I4B)
CALL obj%SetQuality(measures=measures, max_measures=qmax, min_measures=qmin)
CALL Check(1, 0.5_DFP, 0.5_DFP, "prisms: volume")
CALL Check(2, 1.0_DFP / r2, 1.0_DFP / r2, "prisms: edge ratio")
CALL Check(3, 0.0_DFP, 0.0_DFP, "prisms: no radius ratio")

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

!----------------------------------------------------------------------------
!                                                          CheckRadiusRatio
!----------------------------------------------------------------------------

! The radius ratio of a triangle with edges a, b, c, perimeter p and area A
! is 2 r / R = 16 A**2 / (p a b c).

SUBROUTINE CheckRadiusRatio(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! message
  REAL(DFP) :: q1, q2, r13

  r13 = SQRT(13.0_DFP)
  q1 = 16.0_DFP * 0.25_DFP / ((2.0_DFP + r2) * r2)
  q2 = 16.0_DFP * 6.25_DFP / ((2.0_DFP * r13 + r2) * 13.0_DFP * r2)
  CALL Check(3, MIN(q1, q2), MAX(q1, q2), msg)
END SUBROUTINE CheckRadiusRatio

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Initiate the cell measure field of a triangle mesh
!
! The solution uses H1 Lagrange of order 2 and the geometry H1 Lagrange of
! order 1 on small_tri3_mesh. The value of every cell must equal the area
! of the triangle, and the values must add up to the area of the domain.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDOF_) :: fedof, geofedof
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshField_) :: field
CLASS(AbstractMesh_), POINTER :: meshptr => NULL()
INTEGER(I4B) :: iel, telements, nrow, ncol
REAL(DFP) :: xij(3, 20), area, measure, total, totalArea
LOGICAL(LGT) :: isMeasure

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')
meshptr => dom%GetMeshPointer()

CALL fedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, dom=dom, ipType=quadopt%equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureType=[quadopt%GaussLegendre], &
                    quadratureOrder=[4_I4B], quadratureIsOrder=math%yes)

CALL geofedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                       order=1_I4B, dom=dom, ipType=quadopt%equidistance, &
                       quadratureIsHomogeneous=math%yes, &
                       quadratureType=[quadopt%GaussLegendre], &
                       quadratureOrder=[4_I4B], quadratureIsOrder=math%yes)

CALL field%InitiateCellMeasure(name="cellMeasure", engine="NATIVE_SERIAL", &
                               fedof=fedof, geofedof=geofedof)

telements = meshptr%GetTotalElements()
isMeasure = math%yes
total = 0.0_DFP
totalArea = 0.0_DFP

DO iel = 1, telements
  CALL meshptr%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
  area = 0.5_DFP * ABS((xij(1, 2) - xij(1, 1)) * (xij(2, 3) - xij(2, 1)) &
                       - (xij(1, 3) - xij(1, 1)) * (xij(2, 2) - xij(2, 1)))
  CALL field%GetConstantScalarField_(globalElement=iel, ans=measure, &
                                     islocal=math%yes)
  isMeasure = isMeasure .AND. (ABS(measure - area) .LE. tol * area)
  total = total + measure
  totalArea = totalArea + area
END DO

CALL OK(field%IsInitiated(), "field is initiated")
CALL OK(field%GetTotalElements() .EQ. telements, &
        "one value per cell")
CALL OK(isMeasure, "value of each cell equals the area of the triangle")
CALL OK(ABS(total - totalArea) .LE. tol * totalArea, &
        "values add up to the area of the domain")

CALL field%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
NULLIFY (meshptr)

END PROGRAM main

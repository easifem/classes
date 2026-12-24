!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Surface Neumann BC selected by mesh ID, element number and box
!
! The mesh is the square [0, 10] x [0, 10] with two Quadrangle4 cells. The
! bottom edge has a constant flux of 5, so the load is 50 in total.
! The test selects the edge by mesh ID, element number, box, and all of
! them together. The field must be the same each time. If an edge were used
! twice in the last case, its load would be two times too large.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE BoundingBox_Method, ONLY: BoundingBox
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, flux = 5.0_DFP, &
                        zero = 0.0_DFP
CHARACTER(8), PARAMETER :: names(4) = &
                           ["mesh ID ", "elemNum ", "box     ", "together"]
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, nbcField
TYPE(NeumannBC_), TARGET :: nbc
TYPE(NeumannBCPointer_) :: nbcptr(1)
TYPE(MeshSelection_) :: boundary
CLASS(AbstractMesh_), POINTER :: bmesh
REAL(DFP) :: found(50), want(50)
INTEGER(I4B) :: icase, order, elems(10), telems, tsize
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename="./meshdata/square_3x2.h5", mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()
CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)
bmesh => dom%GetMeshPointer(dim=1_I4B)
CALL bmesh%GetElemNum_(meshid=1_I4B, ans=elems, tsize=telems, &
                       islocal=math%no)
nbcptr(1)%ptr => nbc

DO order = 1, 2
  CALL fedof%Initiate( &
    order=order, dom=dom, baseContinuity="H1", &
    baseInterpolation="Lagrange", ipType=ipopt%Equidistance, &
    quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
  CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", &
                  fedof=fedof, geofedof=geofedof)
  CALL nbcField%Initiate(NAME="nbcField", engine="NATIVE_SERIAL", &
                         fedof=fedof, geofedof=geofedof)

  DO icase = 1, SIZE(names)
    label = TRIM(names(icase))//", order="//ToString(order)//": "
    CALL SetBoundary()
    CALL nbc%Initiate(boundary=boundary, dom=dom, idof=1_I4B, &
                      nodalValueType=fevaropt%constant)
    CALL nbc%Set(constantNodalValue=flux)

    CALL u%Set(VALUE=zero)
    CALL u%ApplySurfaceNeumannBC(nbc=nbcptr, nbcField=nbcField, &
                                 scale=1.0_DFP)
    CALL u%Get(VALUE=found, tsize=tsize)
    CALL OK(ABS(SUM(found(1:tsize)) - 50.0_DFP) .LT. tol, &
            label//"total load is 50")

    IF (icase .EQ. 1) want(1:tsize) = found(1:tsize)
    CALL OK(ALL(ABS(found(1:tsize) - want(1:tsize)) .LT. tol), &
            label//"same field as mesh ID")
    CALL nbc%DEALLOCATE()
  END DO

  CALL u%DEALLOCATE()
  CALL nbcField%DEALLOCATE()
  CALL fedof%DEALLOCATE()
END DO

CALL boundary%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! The bottom edge, selected as given by icase
SUBROUTINE SetBoundary()
  CALL boundary%Initiate()
  IF (icase .EQ. 1 .OR. icase .EQ. 4) THEN
    CALL boundary%Add(dim=1, meshID=[1])
  END IF
  IF (icase .EQ. 2 .OR. icase .EQ. 4) THEN
    CALL boundary%Add(dim=1, elemNum=elems(1:telems))
  END IF
  IF (icase .GE. 3) THEN
    CALL boundary%Add(dim=1, box=[BoundingBox( &
                                  nsd=2_I4B, lim=[zero, 10.0_DFP, zero, &
                                                  zero, zero, zero])])
  END IF
  CALL boundary%Set()
END SUBROUTINE SetBoundary

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Surface Neumann BCs of a scalar field in a broken space
!
! In a broken space each cell owns its DOFs, so the flux on a boundary
! face goes to the DOFs of the cell of that face. This is issue #721.
!
! Lines 1 to 4 are the complete boundary of a square. Line 1 has a
! constant flux, and lines 2 to 4 have a polynomial flux. So corner cells
! can have faces with both conditions.
!
! The test uses a quadrangle mesh, a triangle mesh, Lagrange and
! Hierarchical bases, and orders 1 to 3. It checks that:
!
! - the field is the integral of the cell basis times the flux over the
!   boundary faces, which the test computes by quadrature,
! - the order 1 values of line 1 on the quadrangle mesh are 12.5 (flux 5
!   times face length 5, divided over two vertices).

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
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
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(18), PARAMETER :: meshes(2) = &
                            ["square_3x2.h5     ", "small_tri3_mesh.h5"]
CHARACTER(*), PARAMETER :: meshdir = "./meshdata/"
CHARACTER(12), PARAMETER :: bases(2) = ["Lagrange    ", "Hierarchical"]
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP, constVal = 5.0_DFP

TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, nbcField
TYPE(NeumannBC_), TARGET :: nbc(2)
TYPE(NeumannBCPointer_) :: nbcptr(2)
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
INTEGER(I4B) :: imesh, ibase, order
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)
funcptr => Flux

DO imesh = 1, SIZE(meshes)
  CALL meshfile%Initiate(filename=meshdir//TRIM(meshes(imesh)), mode="READ")
  CALL meshfile%OPEN()
  CALL dom%Initiate(meshfile, "")
  CALL meshfile%DEALLOCATE()
  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", &
                         ipType=ipopt%Equidistance)

  DO ibase = 1, SIZE(bases)
    DO order = 1, 3
      label = TRIM(meshes(imesh))//" "//TRIM(bases(ibase))//" order="// &
              ToString(order)//": "
      CALL TestNBC()
    END DO
  END DO

  CALL geofedof%DEALLOCATE()
  CALL dom%DEALLOCATE()
END DO

CONTAINS

!----------------------------------------------------------------------------
!                                                                     TestNBC
!----------------------------------------------------------------------------

SUBROUTINE TestNBC()
  REAL(DFP), ALLOCATABLE :: found(:), want(:)
  INTEGER(I4B) :: tsize

  CALL fedof%Initiate( &
    order=order, dom=dom, baseContinuity="H1", &
    baseInterpolation=TRIM(bases(ibase)), isBrokenSpace=math%yes, &
    ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[8_I4B])
  CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", &
                  fedof=fedof, geofedof=geofedof)
  CALL nbcField%Initiate(NAME="nbcField", engine="NATIVE_SERIAL", &
                         fedof=fedof, geofedof=geofedof)
  CALL InitiateBC()

  ALLOCATE (found(fedof%GetTotalDOF()), want(fedof%GetTotalDOF()))

  ! Test 1: both conditions
  CALL u%Set(VALUE=0.0_DFP)
  CALL u%ApplySurfaceNeumannBC(nbc=nbcptr, nbcField=nbcField, &
                               scale=2.0_DFP)
  want = 0.0_DFP
  CALL AddReference(1_I4B, want)
  CALL AddReference(2_I4B, want)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found - 2.0_DFP * want) .LT. tol), label//"values")

  ! Test 2: constant flux on line 1, known values
  IF (imesh .EQ. 1 .AND. order .EQ. 1) THEN
    CALL u%Set(VALUE=0.0_DFP)
    CALL u%ApplySurfaceNeumannBC(nbc=nbcptr(2:2), nbcField=nbcField, &
                                 scale=1.0_DFP)
    CALL u%Get(VALUE=found, tsize=tsize)
    CALL OK(COUNT(ABS(found - 12.5_DFP) .LT. tol) .EQ. 4 .AND. &
            COUNT(ABS(found) .LT. tol) .EQ. 4, label//"known values")
  END IF

  CALL nbc(1)%DEALLOCATE()
  CALL nbc(2)%DEALLOCATE()
  CALL nbcField%DEALLOCATE()
  CALL u%DEALLOCATE()
  CALL fedof%DEALLOCATE()
END SUBROUTINE TestNBC

!----------------------------------------------------------------------------
!                                                                  InitiateBC
!----------------------------------------------------------------------------

! nbc(1): user function on lines 2, 3 and 4, nbc(2): constant on line 1.
SUBROUTINE InitiateBC()
  TYPE(MeshSelection_) :: boundary
  TYPE(UserFunction_), POINTER :: func
  !! nbc frees it

  CALL boundary%Initiate(isSelectionByMeshID=math%yes)
  CALL boundary%Add(dim=1, meshID=[2, 3, 4])
  CALL boundary%Set()
  CALL nbc(1)%Initiate(boundary=boundary, dom=dom, idof=1_I4B, &
                       isUserFunction=math%yes, &
                       nodalValueType=fevaropt%space)
  ALLOCATE (func)
  CALL func%Initiate(name="q", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=4_I4B, &
                     numReturns=1_I4B)
  CALL func%SetScalarFunctionPointer(funcptr)
  CALL nbc(1)%Set(userFunction=func)
  CALL boundary%DEALLOCATE()

  CALL boundary%Initiate(isSelectionByMeshID=math%yes)
  CALL boundary%Add(dim=1, meshID=[1])
  CALL boundary%Set()
  CALL nbc(2)%Initiate(boundary=boundary, dom=dom, idof=1_I4B, &
                       nodalValueType=fevaropt%constant)
  CALL nbc(2)%Set(constantNodalValue=constVal)
  CALL boundary%DEALLOCATE()

  nbcptr(1)%ptr => nbc(1)
  nbcptr(2)%ptr => nbc(2)
END SUBROUTINE InitiateBC

!----------------------------------------------------------------------------
!                                                                AddReference
!----------------------------------------------------------------------------

! Add the integral of the cell basis times the exact flux to want
SUBROUTINE AddReference(ibc, want)
  INTEGER(I4B), INTENT(IN) :: ibc
  REAL(DFP), INTENT(INOUT) :: want(:)

  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(3, 8), args(4), q
  INTEGER(I4B) :: con(100), tcon, ii, ips, iel, iface, nrow, ncol

  args = 0.0_DFP
  mesh => dom%GetMeshPointer()

  DO ii = 1, nbc(ibc)%GetTotalElemToFace()
    CALL nbc(ibc)%GetElemToFace(indx=ii, localCellNumber=iel, &
                                localFaceNumber=iface)
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    feptr => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL feptr%GetGlobalFacetElemShapeData2( &
      geofeptr=geofeptr, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=con, tsize=tcon)
    DO ips = 1, facetElemsd%nips
      q = constVal
      IF (ibc .EQ. 1) THEN
        args(1:2) = facetElemsd%coord(1:2, ips)
        CALL Flux(args, 4_I4B, q)
      END IF
      q = q * facetElemsd%js(ips) * facetElemsd%ws(ips)
      want(con(1:tcon)) = want(con(1:tcon)) + q * elemsd%N(1:tcon, ips)
    END DO
  END DO

  NULLIFY (mesh, feptr, geofeptr)
END SUBROUTINE AddReference

!----------------------------------------------------------------------------
!                                                                        Flux
!----------------------------------------------------------------------------

! Polynomial of degree `order`, so that the basis can represent it
SUBROUTINE Flux(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  REAL(DFP) :: x, y

  x = 0.1_DFP * args(1)
  y = 0.1_DFP * args(2)
  ans = 1.0_DFP + 2.0_DFP * x - 3.0_DFP * y
  IF (order .GE. 2) ans = ans + x**2 + 2.0_DFP * y**2
  IF (order .GE. 3) ans = ans + 3.0_DFP * x**3 - y**3
END SUBROUTINE Flux

END PROGRAM main

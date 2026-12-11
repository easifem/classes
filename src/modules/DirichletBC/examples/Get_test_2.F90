!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Space-time values of a Dirichlet BC in a broken space
!
! The space of u is broken (order 2, see Get_test_2.toml), and time is
! linear. The condition acts on the complete boundary of a square with
! two quadrangles, which has six boundary faces. This is issue #721.
!
! The tests use a user function g(x, y, t), and then a constant value.
! They check that:
!
! - Get gives 18 DOFs (three for each face) and two time values,
! - at each time, the trace of u on each boundary face is the boundary
!   value. Other DOFs have a wrong value, so a wrong DOF changes the trace,
! - ApplyDirichletBC gives the same values,
! - GetTotalDirichletBCIndex counts 36 indices.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshSelection_Class, ONLY: MeshSelection_
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Get_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP, wrong = 77.0_DFP, &
                        constVal = 2.5_DFP, &
                        times(2) = [0.5_DFP, 1.5_DFP]

TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: u
TYPE(MeshSelection_) :: boundary
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

funcptr => BoundaryValue

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1, 2, 3, 4])
CALL boundary%Set()

! Test 1: user function
CALL TestBC(isUserFunction=math%yes, label="function: ")

! Test 2: constant value
CALL TestBC(isUserFunction=math%no, label="constant: ")

CALL boundary%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                     TestBC
!----------------------------------------------------------------------------

SUBROUTINE TestBC(isUserFunction, label)
  LOGICAL(LGT), INTENT(IN) :: isUserFunction
  CHARACTER(*), INTENT(IN) :: label

  TYPE(DirichletBC_), TARGET :: dbc
  TYPE(DirichletBCPointer_) :: dbcvec(1)
  TYPE(UserFunction_), POINTER :: func
  !! dbc frees it
  INTEGER(I4B) :: nodeNum(100), nrow, ncol, ii, jj, tsize
  REAL(DFP) :: nodalValue(100, 2), sol(18, 2), found(18)

  IF (isUserFunction) THEN
    CALL dbc%Initiate(boundary=boundary, dom=dom, isUserFunction=math%yes, &
                      nodalValueType=fevaropt%spacetime)
    ALLOCATE (func)
    CALL func%Initiate(name="g", returnType=fevaropt%scalar, &
                       argType=fevaropt%spacetime, numArgs=4_I4B, &
                       numReturns=1_I4B)
    CALL func%SetScalarFunctionPointer(funcptr)
    CALL dbc%Set(userFunction=func)
  ELSE
    CALL dbc%Initiate(boundary=boundary, dom=dom, &
                      nodalValueType=fevaropt%constant)
    CALL dbc%Set(constantNodalValue=constVal)
  END IF

  CALL dbc%Get(fedof=fedof, geofedof=geofedof, timefedof=timefedof, &
               nodeNum=nodeNum, nodalValue=nodalValue, nrow=nrow, &
               ncol=ncol, times=times)
  CALL OK(nrow .EQ. 18 .AND. ncol .EQ. 2, label//"size")

  sol = wrong
  DO jj = 1, ncol
    DO ii = 1, nrow
      sol(nodeNum(ii), jj) = nodalValue(ii, jj)
    END DO
  END DO

  CALL OK(TraceError(dbc, sol(:, 1), times(1), isUserFunction) .LT. tol, &
          label//"trace at time 1")
  CALL OK(TraceError(dbc, sol(:, 2), times(2), isUserFunction) .LT. tol, &
          label//"trace at time 2")

  CALL u%Set(VALUE=wrong)
  CALL u%ApplyDirichletBC(dbc=dbc, times=times)
  DO jj = 1, 2
    CALL u%Get(VALUE=found, tsize=tsize, timeCompo=jj)
    CALL OK(ALL(ABS(found - sol(:, jj)) .LT. tol), &
            label//"ApplyDirichletBC")
  END DO

  dbcvec(1)%ptr => dbc
  CALL OK(u%GetTotalDirichletBCIndex(dbc=dbcvec) .EQ. 36, &
          label//"GetTotalDirichletBCIndex")

  CALL dbc%DEALLOCATE()
END SUBROUTINE TestBC

!----------------------------------------------------------------------------
!                                                                 TraceError
!----------------------------------------------------------------------------

! Largest difference between the trace of sol and the boundary value
FUNCTION TraceError(dbc, sol, time, isUserFunction) RESULT(ans)
  TYPE(DirichletBC_), INTENT(INOUT) :: dbc
  REAL(DFP), INTENT(IN) :: sol(:), time
  LOGICAL(LGT), INTENT(IN) :: isUserFunction
  REAL(DFP) :: ans

  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(3, 8), args(4), want, trace
  INTEGER(I4B) :: con(9), tcon, ii, ips, iel, iface, nrow, ncol

  ans = 0.0_DFP
  args = 0.0_DFP
  args(4) = time
  mesh => dom%GetMeshPointer()

  DO ii = 1, dbc%GetTotalElemToFace()
    CALL dbc%GetElemToFace(indx=ii, localCellNumber=iel, &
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
      want = constVal
      IF (isUserFunction) THEN
        args(1:2) = facetElemsd%coord(1:2, ips)
        CALL BoundaryValue(args, 4_I4B, want)
      END IF
      trace = DOT_PRODUCT(elemsd%N(1:tcon, ips), sol(con(1:tcon)))
      ans = MAX(ans, ABS(want - trace))
    END DO
  END DO

  NULLIFY (mesh, feptr, geofeptr)
END FUNCTION TraceError

!----------------------------------------------------------------------------
!                                                              BoundaryValue
!----------------------------------------------------------------------------

! Order 2 in space and order 1 in time, so that the trace is exact
SUBROUTINE BoundaryValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  REAL(DFP) :: x, y

  x = 0.1_DFP * args(1)
  y = 0.1_DFP * args(2)
  ans = (1.0_DFP + 2.0_DFP * x - 3.0_DFP * y + x**2 + 2.0_DFP * y**2) * &
        (1.0_DFP + 3.0_DFP * args(4))
END SUBROUTINE BoundaryValue

END PROGRAM main

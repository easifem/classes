!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Set a space-time scalar field with a hierarchical time basis
!
! v has order 2 Lagrange in space (15 DOFs on square_3x2.h5) and order 3
! hierarchical in time (four time components). The function
! f(x, y, t) = 1 + x**2 + (3 + x) t + 2 t**2 - y t**3 is in this space, so
! the field must be equal to f at every time:
!
!   sum_a N_a(t) v_a = w(t)
!
! Here, w is the scalar field on the same FEDOF, set by f at time t.
!
! Time components 1 and 2 are the values at the ends of the time element.
! Without `times`, the field is f(x, y, 0) at every time, so the other time
! components are 0.
!
! A field made with `timeCompo` and no time FEDOF has point values in time.
!
! In a debug build, `times` of a wrong size and an orthogonal time basis
! raise an error.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ScalarField_Class, ONLY: ScalarField_
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: times(2) = [0.5_DFP, 2.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof, fedof2
TYPE(TimeFEDOF_), TARGET :: timefedof, timefedof1, timefedof3
TYPE(STScalarField_) :: u, v, v0, v1
TYPE(ScalarField_) :: w
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: procptr
CLASS(AbstractOneDimFE_), POINTER :: fe
TYPE(ElemShapeData_) :: elemsd, geoElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: found(15, 4), want(15)
INTEGER(I4B) :: ii, tsize
LOGICAL :: isok
#ifdef DEBUG_VER
TYPE(TimeFEDOF_), TARGET :: timefedof2
TYPE(STScalarField_) :: v2
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)
CALL func%Initiate(NAME="func", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=1)
procptr => cubicFunc
CALL func%SetScalarFunctionPointer(func=procptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL fedof2%Initiate(order=2, dom=dom, baseContinuity="H1", &
                     baseInterpolation="Lagrange", &
                     ipType=TypeQuadratureOpt%equidistance)
CALL timefedof3%Initiate(order=3, baseContinuity="H1", &
                         baseInterpolation="Hierarchical", &
                         quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL timefedof1%Initiate(order=1, baseContinuity="H1", &
                         baseInterpolation="Hierarchical", &
                         quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL v%Initiate(NAME="v", engine="NATIVE_SERIAL", fedof=fedof2, &
                geofedof=geofedof, timefedof=timefedof3)
CALL v1%Initiate(NAME="v1", engine="NATIVE_SERIAL", fedof=fedof2, &
                 geofedof=geofedof, timefedof=timefedof1)
CALL v0%Initiate(NAME="v0", engine="NATIVE_SERIAL", fedof=fedof2, &
                 geofedof=geofedof, timeCompo=2_I4B)
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof2, &
                geofedof=geofedof)

! Test 1: order 3, the ends of the time element
CALL v%Set(VALUE=-1.0_DFP)
CALL v%SetByFunction(func=func, times=times)
DO ii = 1, 4
  CALL v%Get(VALUE=found(:, ii), tsize=tsize, timeCompo=ii)
END DO
DO ii = 1, 2
  CALL GetWant(times(ii))
  CALL OK(ALL(ABS(found(:, ii) - want) .LT. tol), "order 3: end value")
END DO

! Test 2: order 3, inside the time element. The points are not the
! quadrature points of the projection.
CALL timefedof3%SetFE()
fe => timefedof3%GetFEPointer()
CALL fe%GetQuadraturePoints(quad)
quad%points(1, :) = 0.8_DFP * quad%points(1, :) + 0.05_DFP
CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                   geoElemsd=geoElemsd, quad=quad, &
                                   doNotInitQuad=math%yes)
isok = elemsd%nips .GE. 4
DO ii = 1, elemsd%nips
  CALL GetWant(elemsd%coord(1, ii))
  isok = isok .AND. ALL(ABS(MATMUL(found, elemsd%N(1:4, ii)) - want) &
                        .LT. tol)
END DO
CALL OK(isok, "order 3: values inside the time element")

! Test 3: without times, f(x, y, 0) at every time
CALL v%Set(VALUE=-1.0_DFP)
CALL v%SetByFunction(func=func)
CALL GetWant(0.0_DFP)
DO ii = 1, 4
  CALL v%Get(VALUE=found(:, ii), tsize=tsize, timeCompo=ii)
END DO
CALL OK(ALL(ABS(found(:, 1) - want) .LT. tol) .AND. &
        ALL(ABS(found(:, 2) - want) .LT. tol), "without times: end values")
CALL OK(ALL(ABS(found(:, 3:4)) .LT. tol), "without times: others are 0")

! Test 4: order 1 has the two end values only
CALL v1%SetByFunction(func=func, times=times)
DO ii = 1, 2
  CALL v1%Get(VALUE=found(:, ii), tsize=tsize, timeCompo=ii)
  CALL GetWant(times(ii))
  CALL OK(ALL(ABS(found(:, ii) - want) .LT. tol), "order 1: end value")
END DO

! Test 5: no time FEDOF, with and without times
CALL v0%SetByFunction(func=func, times=times)
DO ii = 1, 2
  CALL v0%Get(VALUE=found(:, ii), tsize=tsize, timeCompo=ii)
  CALL GetWant(times(ii))
  CALL OK(ALL(ABS(found(:, ii) - want) .LT. tol), "no timefedof: value")
END DO
CALL v0%SetByFunction(func=func)
CALL GetWant(0.0_DFP)
DO ii = 1, 2
  CALL v0%Get(VALUE=found(:, ii), tsize=tsize, timeCompo=ii)
  CALL OK(ALL(ABS(found(:, ii) - want) .LT. tol), &
          "no timefedof, without times: f(x, y, 0)")
END DO

#ifdef DEBUG_VER
! Test 6: errors
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL v%SetByFunction(func=func, times=[0.0_DFP, 1.0_DFP, 2.0_DFP])
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "size of times: error")

CALL timefedof2%Initiate(order=1, baseContinuity="H1", &
                         baseInterpolation="Orthogonal", &
                         quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL v2%Initiate(NAME="v2", engine="NATIVE_SERIAL", fedof=fedof2, &
                 geofedof=geofedof, timefedof=timefedof2)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL v2%SetByFunction(func=func, times=times)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "orthogonal: error")
CALL e%SetStopOnError(math%yes)
CALL v2%DEALLOCATE()
CALL timefedof2%DEALLOCATE()
#endif

CALL w%DEALLOCATE()
CALL v1%DEALLOCATE()
CALL v0%DEALLOCATE()
CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof1%DEALLOCATE()
CALL timefedof3%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof2%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! want is the scalar field set by f at time t
SUBROUTINE GetWant(t)
  REAL(DFP), INTENT(IN) :: t
  CALL w%Set(VALUE=-2.0_DFP)
  CALL w%SetByFunction(func=func, times=t)
  CALL w%Get(VALUE=want, tsize=tsize)
END SUBROUTINE GetWant

SUBROUTINE cubicFunc(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  REAL(DFP) :: t
  t = args(4)
  ans = 1.0_DFP + args(1)**2 + (3.0_DFP + args(1)) * t &
        + 2.0_DFP * t**2 - args(2) * t**3
END SUBROUTINE cubicFunc

END PROGRAM main

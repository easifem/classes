!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Set a space-time vector field with a hierarchical time basis
!
! u has two space components, order 2 Lagrange in space (15 DOFs on
! square_3x2.h5) and order 3 hierarchical in time (four time components).
! The function f(x, y, t) = [x**2 + y t**3, x y - t**2] is in this space,
! so the field must be equal to f at every time:
!
!   sum_a N_a(t) u_a = v(t)
!
! Here, v is the vector field on the same FEDOF, set by f at time t.
!
! Time components 1 and 2 are the values at the ends of the time element.
! Without `times`, the field is f(x, y, 0) at every time, so the other time
! components are 0.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceVectorSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "SetByFunction_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: times(2) = [0.5_DFP, 2.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof, timefedof3
TYPE(STVectorField_) :: u0, u
TYPE(VectorField_) :: v
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceVectorSubroutine), POINTER :: procptr
CLASS(AbstractOneDimFE_), POINTER :: fe
TYPE(ElemShapeData_) :: elemsd, geoElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: found(15, 2, 4), want(15, 2)
INTEGER(I4B) :: ii, ispace
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL func%Initiate(NAME="f", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=2)
procptr => vectorFunc
CALL func%SetVectorFunctionPointer(func=procptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u0%ImportFromToml(tomlName="u", filename=tomlFileName, &
                       fedof=fedof, geofedof=geofedof, &
                       timefedof=timefedof, dom=dom)
CALL timefedof3%Initiate(order=3, baseContinuity="H1", &
                         baseInterpolation="Hierarchical", &
                         quadratureType=TypeQuadratureOpt%GaussLegendre)
CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof, timefedof=timefedof3)
CALL v%Initiate(NAME="v", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof)

! Test 1: the ends of the time element
CALL u%Set(VALUE=-1.0_DFP)
CALL u%SetByFunction(func=func, times=times)
CALL GetFound()
DO ii = 1, 2
  CALL GetWant(times(ii))
  CALL OK(ALL(ABS(found(:, :, ii) - want) .LT. tol), "end value")
END DO

! Test 2: inside the time element. The points are not the quadrature points
! of the projection.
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
  DO ispace = 1, 2
    isok = isok .AND. ALL(ABS(MATMUL(found(:, ispace, :), &
                                     elemsd%N(1:4, ii)) &
                              - want(:, ispace)) .LT. tol)
  END DO
END DO
CALL OK(isok, "values inside the time element")

! Test 3: without times, f(x, y, 0) at every time
CALL u%Set(VALUE=-1.0_DFP)
CALL u%SetByFunction(func=func)
CALL GetFound()
CALL GetWant(0.0_DFP)
CALL OK(ALL(ABS(found(:, :, 1) - want) .LT. tol) .AND. &
        ALL(ABS(found(:, :, 2) - want) .LT. tol), "without times: end values")
CALL OK(ALL(ABS(found(:, :, 3:4)) .LT. tol), "without times: others are 0")

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL u0%DEALLOCATE()
CALL timefedof3%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! found is all values of u
SUBROUTINE GetFound()
  INTEGER(I4B) :: a, b, tsize
  DO a = 1, 4
    DO b = 1, 2
      CALL u%Get(VALUE=found(:, b, a), tsize=tsize, spaceCompo=b, &
                 timeCompo=a)
    END DO
  END DO
END SUBROUTINE GetFound

! want is the vector field set by f at time t
SUBROUTINE GetWant(t)
  REAL(DFP), INTENT(IN) :: t
  INTEGER(I4B) :: b, tsize
  CALL v%Set(VALUE=-2.0_DFP)
  CALL v%SetByFunction(func=func, times=[t])
  DO b = 1, 2
    CALL v%Get(VALUE=want(:, b), tsize=tsize, spaceCompo=b)
  END DO
END SUBROUTINE GetWant

SUBROUTINE vectorFunc(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 2
  ans(1) = args(1)**2 + args(2) * args(4)**3
  ans(2) = args(1) * args(2) - args(4)**2
END SUBROUTINE vectorFunc

END PROGRAM main

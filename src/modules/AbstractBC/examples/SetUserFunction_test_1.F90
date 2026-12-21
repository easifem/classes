!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Give a boundary condition a user function
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The boundary is line 1, the bottom edge, with nodes 1 (0, 0),
! 5 (5, 0) and 2 (10, 0). The space is H1 Lagrange of order 1, so the
! vertex DOF of a node is its node number.
!
! The user function is g(x, y, z, t) = 1 + x. It takes four arguments,
! returns a scalar and its argument type is the nodal value type
! (space), as Get requires.
!
! The object owns the function given to SetUserFunction or to
! Set(userFunction): Deallocate frees it. So the test allocates the
! function with ALLOCATE and does not free it.
!
! The tests check that:
!
! - SetUserFunction makes IsUseFunction true,
! - GetParam gives isUserFunction and useFunction as true,
! - Get gives g at each boundary node: 1, 6 and 11,
! - Set(userFunction) works the same way,
! - a new function replaces the old one, and the object frees the old one,
! - the function that is set already can be set again.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
TYPE(DirichletBC_) :: obj
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr, otherptr

CALL e%SetQuietMode(math%yes)

funcptr => BoundaryValue
otherptr => OtherValue

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)

CALL fedof%Initiate( &
  order=1_I4B, dom=dom, baseContinuity="H1", baseInterpolation="Lagrange", &
  isBrokenSpace=math%no, ipType=ipopt%Equidistance, &
  quadratureIsHomogeneous=math%yes, &
  quadratureType=[quadopt%GaussLegendre], &
  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Test 1: SetUserFunction
BLOCK
  TYPE(UserFunction_), POINTER :: func
  LOGICAL(LGT) :: isUserFunction, useFunction

  CALL obj%Initiate(boundary=boundary, dom=dom, &
                    nodalValueType=fevaropt%space)
  CALL OK(.NOT. obj%IsUseFunction(), "before: IsUseFunction is false")

  func => NewFunction()
  CALL obj%SetUserFunction(func)
  func => NULL()

  CALL obj%GetParam(isUserFunction=isUserFunction, useFunction=useFunction)
  CALL OK(obj%IsUseFunction(), "SetUserFunction: IsUseFunction")
  CALL OK(isUserFunction .AND. useFunction, "SetUserFunction: GetParam")
  CALL OK(HasFunctionValues(), "SetUserFunction: Get gives g")
END BLOCK

! Test 2: Set(userFunction) needs isUserFunction at Initiate
BLOCK
  TYPE(UserFunction_), POINTER :: func

  CALL obj%Initiate(boundary=boundary, dom=dom, isUserFunction=math%yes, &
                    nodalValueType=fevaropt%space)
  func => NewFunction()
  CALL obj%Set(userFunction=func)
  func => NULL()

  CALL OK(obj%IsUseFunction(), "Set(userFunction): IsUseFunction")
  CALL OK(HasFunctionValues(), "Set(userFunction): Get gives g")
END BLOCK

! Test 3: replace the function. The object frees the old one, so the
! test has no memory leak.
BLOCK
  TYPE(UserFunction_), POINTER :: func

  func => NewFunction()
  CALL func%SetScalarFunctionPointer(otherptr)
  CALL obj%SetUserFunction(func)
  CALL OK(.NOT. HasFunctionValues(), "new function: Get gives other values")

  func => NewFunction()
  CALL obj%Set(userFunction=func)
  CALL OK(HasFunctionValues(), "new function: Get gives g")

  ! The same function again: the object must not free it
  CALL obj%SetUserFunction(func)
  func => NULL()
  CALL OK(HasFunctionValues(), "same function: Get gives g")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                               NewFunction
!----------------------------------------------------------------------------

! Allocate a user function for g
FUNCTION NewFunction() RESULT(ans)
  TYPE(UserFunction_), POINTER :: ans
  ALLOCATE (ans)
  CALL ans%Initiate(name="g", returnType=fevaropt%scalar, &
                    argType=fevaropt%space, numArgs=4_I4B, &
                    numReturns=1_I4B)
  CALL ans%SetScalarFunctionPointer(funcptr)
END FUNCTION NewFunction

!----------------------------------------------------------------------------
!                                                         HasFunctionValues
!----------------------------------------------------------------------------

! True if Get gives g = 1 + x at the bottom nodes 1, 5 and 2
FUNCTION HasFunctionValues() RESULT(ans)
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: nodeNum(20), nrow, ncol, ii
  REAL(DFP) :: nodalValue(20, 2), want

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)

  ans = (nrow .EQ. 3) .AND. (ncol .EQ. 1)
  IF (.NOT. ans) RETURN

  DO ii = 1, nrow
    SELECT CASE (nodeNum(ii))
    CASE (1)
      want = 1.0_DFP
    CASE (5)
      want = 6.0_DFP
    CASE (2)
      want = 11.0_DFP
    CASE DEFAULT
      ans = .FALSE.
      RETURN
    END SELECT
    ans = ans .AND. (ABS(nodalValue(ii, 1) - want) .LT. tol)
  END DO
END FUNCTION HasFunctionValues

!----------------------------------------------------------------------------
!                                                             BoundaryValue
!----------------------------------------------------------------------------

! g(x, y, z, t) = 1 + x
SUBROUTINE BoundaryValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans

  ans = 1.0_DFP + args(1)
END SUBROUTINE BoundaryValue

!----------------------------------------------------------------------------
!                                                                OtherValue
!----------------------------------------------------------------------------

! 5 + x
SUBROUTINE OtherValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans

  ans = 5.0_DFP + args(1)
END SUBROUTINE OtherValue

END PROGRAM main

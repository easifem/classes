!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Shape of data inside an element for each rank and varType
!
! AbstractMeshFieldGetShapeAndSize returns the shape s(1:tsize) of the
! data stored in one element for a given rank and varType. This is the
! value of s which should be given to Initiate. No mesh is needed.
!
! | rank   | constant     | space             | time              |
! |--------|--------------|-------------------|-------------------|
! | scalar | [1]          | [nns]             | [nnt]             |
! | vector | [c]          | [c, nns]          | [c, nnt]          |
! | matrix | [d1, d2]     | [d1, d2, nns]     | [d1, d2, nnt]     |
!
! For spaceTime the shape ends with [nns, nnt].

PROGRAM main
USE AbstractMeshField_Class, ONLY: AbstractMeshFieldGetShapeAndSize
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nns = 3, nnt = 2, spaceCompo = 2, &
                           dim1 = 2, dim2 = 3

CALL e%SetQuietMode(math%yes)

! Test 1: scalar
BLOCK
  INTEGER(I4B) :: s(4), tsize

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%scalar, varType=fevaropt%constant, s=s, tsize=tsize)
  CALL OK(Same(s, tsize, [1]), "scalar, constant")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%scalar, varType=fevaropt%space, s=s, tsize=tsize, &
    nns=nns)
  CALL OK(Same(s, tsize, [nns]), "scalar, space")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%scalar, varType=fevaropt%time, s=s, tsize=tsize, &
    nnt=nnt)
  CALL OK(Same(s, tsize, [nnt]), "scalar, time")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%scalar, varType=fevaropt%spaceTime, s=s, &
    tsize=tsize, nns=nns, nnt=nnt)
  CALL OK(Same(s, tsize, [nns, nnt]), "scalar, spaceTime")
END BLOCK

! Test 2: vector
BLOCK
  INTEGER(I4B) :: s(4), tsize

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%vector, varType=fevaropt%constant, s=s, tsize=tsize, &
    spaceCompo=spaceCompo)
  CALL OK(Same(s, tsize, [spaceCompo]), "vector, constant")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%vector, varType=fevaropt%space, s=s, tsize=tsize, &
    spaceCompo=spaceCompo, nns=nns)
  CALL OK(Same(s, tsize, [spaceCompo, nns]), "vector, space")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%vector, varType=fevaropt%time, s=s, tsize=tsize, &
    spaceCompo=spaceCompo, nnt=nnt)
  CALL OK(Same(s, tsize, [spaceCompo, nnt]), "vector, time")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%vector, varType=fevaropt%spaceTime, s=s, &
    tsize=tsize, spaceCompo=spaceCompo, nns=nns, nnt=nnt)
  CALL OK(Same(s, tsize, [spaceCompo, nns, nnt]), "vector, spaceTime")
END BLOCK

! Test 3: matrix
BLOCK
  INTEGER(I4B) :: s(4), tsize

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%matrix, varType=fevaropt%constant, s=s, tsize=tsize, &
    dim1=dim1, dim2=dim2)
  CALL OK(Same(s, tsize, [dim1, dim2]), "matrix, constant")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%matrix, varType=fevaropt%space, s=s, tsize=tsize, &
    dim1=dim1, dim2=dim2, nns=nns)
  CALL OK(Same(s, tsize, [dim1, dim2, nns]), "matrix, space")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%matrix, varType=fevaropt%time, s=s, tsize=tsize, &
    dim1=dim1, dim2=dim2, nnt=nnt)
  CALL OK(Same(s, tsize, [dim1, dim2, nnt]), "matrix, time")

  CALL AbstractMeshFieldGetShapeAndSize( &
    rank=fevaropt%matrix, varType=fevaropt%spaceTime, s=s, &
    tsize=tsize, dim1=dim1, dim2=dim2, nns=nns, nnt=nnt)
  CALL OK(Same(s, tsize, [dim1, dim2, nns, nnt]), "matrix, spaceTime")
END BLOCK

CONTAINS

! True if s(1:tsize) equals want
FUNCTION Same(s, tsize, want) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: s(:), tsize, want(:)
  LOGICAL(LGT) :: ans
  ans = tsize .EQ. SIZE(want)
  IF (ans) ans = ALL(s(1:tsize) .EQ. want)
END FUNCTION Same

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: RefCoord accepts the same interpolation names for every shape
!
! The first four letters of `baseInterpolation` select the domain.
! Lagrange and serendipity names give the unit element.
! Hierarchy and orthogonal names give the biunit element.
! The quadrangle and the hexahedron are biunit for every name.

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefPrism_Class, ONLY: RefPrism_
USE RefPyramid_Class, ONLY: RefPyramid_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CHARACTER(*), PARAMETER :: unitNames(6) = [CHARACTER(24) :: &
                                           "Lagrange", &
                                           "LagrangePolynomial", &
                                           "LagrangeInterpolation", &
                                           "Serendipity", &
                                           "SerendipityPolynomial", &
                                           "SerendipityInterpolation"]

CHARACTER(*), PARAMETER :: biunitNames(11) = [CHARACTER(24) :: &
                                              "Hierarchy", &
                                              "HierarchyPolynomial", &
                                              "HierarchyInterpolation", &
                                              "HierarchicalPolynomial", &
                                              "Heirarchy", &
                                              "HeirarchyPolynomial", &
                                              "HeirarchyInterpolation", &
                                              "HeirarchicalPolynomial", &
                                              "Orthogonal", &
                                              "OrthogonalPolynomial", &
                                              "OrthogonalInterpolation"]

TYPE(RefTriangle_) :: triangle
TYPE(RefTetrahedron_) :: tetrahedron
TYPE(RefPrism_) :: prism
TYPE(RefPyramid_) :: pyramid
TYPE(RefQuadrangle_) :: quadrangle
TYPE(RefHexahedron_) :: hexahedron

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL e%InitCounter()

! Test 1: the first node is at 0 in the unit element
BLOCK
  CALL OK(HasFirstNode(triangle, unitNames, 0.0_DFP), &
          "triangle: unit names")
  CALL OK(HasFirstNode(tetrahedron, unitNames, 0.0_DFP), &
          "tetrahedron: unit names")
  CALL OK(HasFirstNode(prism, unitNames, 0.0_DFP), "prism: unit names")
  CALL OK(HasFirstNode(pyramid, unitNames, 0.0_DFP), &
          "pyramid: unit names")
END BLOCK

! Test 2: x and y of the first node are -1 in the biunit element
BLOCK
  CALL OK(HasFirstNode(triangle, biunitNames, -1.0_DFP), &
          "triangle: biunit names")
  CALL OK(HasFirstNode(tetrahedron, biunitNames, -1.0_DFP), &
          "tetrahedron: biunit names")
  CALL OK(HasFirstNode(prism, biunitNames, -1.0_DFP), &
          "prism: biunit names")
  CALL OK(HasFirstNode(pyramid, biunitNames, -1.0_DFP), &
          "pyramid: biunit names")
END BLOCK

! Test 3: the quadrangle and the hexahedron are always biunit
BLOCK
  CALL OK(HasFirstNode(quadrangle, unitNames, -1.0_DFP), &
          "quadrangle: unit names")
  CALL OK(HasFirstNode(quadrangle, biunitNames, -1.0_DFP), &
          "quadrangle: biunit names")
  CALL OK(HasFirstNode(hexahedron, unitNames, -1.0_DFP), &
          "hexahedron: unit names")
  CALL OK(HasFirstNode(hexahedron, biunitNames, -1.0_DFP), &
          "hexahedron: biunit names")
END BLOCK

! Test 4: none of the names above raises an error
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 0, "valid names: no error")

! Test 5: the error for an unknown name shows the interpolation name.
! The messages go to a scratch file, because in a debug build the [END]
! message of GetRefDomain replaces the error in GetLastMessage.
BLOCK
  CHARACTER(:), ALLOCATABLE :: domain
  CHARACTER(512) :: line, msg
  INTEGER(I4B) :: logUnit, ios
  LOGICAL(LGT) :: found

  OPEN (NEWUNIT=logUnit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL e%SetLogFileUnit(logUnit)
  CALL e%SetLogActive(math%yes)
  CALL e%InitCounter()
  domain = prism%GetRefDomain(baseInterpolation="Unknown", &
                              baseContinuity="H1")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "unknown name: one error")
  CALL e%SetLogActive(math%no)

  found = math%no
  REWIND (logUnit)
  readLoop: DO
    READ (logUnit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "[ERROR]") .GT. 0 .AND. &
        INDEX(line, "baseInterpolation=Unknown") .GT. 0) found = math%yes
  END DO readLoop
  CLOSE (logUnit)
  CALL OK(found, "unknown name: the message names baseInterpolation")
  CALL OK(domain .EQ. "UNIT", "unknown name: the domain is UNIT")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL e%InitCounter()

CONTAINS

! True if x and y of the first node are val for every name
FUNCTION HasFirstNode(obj, names, val) RESULT(ans)
  CLASS(AbstractRefElement_), INTENT(IN) :: obj
  !! reference element
  CHARACTER(*), INTENT(IN) :: names(:)
  !! names of the interpolation
  REAL(DFP), INTENT(IN) :: val
  !! expected x and y of the first node
  LOGICAL(LGT) :: ans
  !! result of the check

  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: ii

  ans = .TRUE.
  DO ii = 1, SIZE(names)
    x = obj%RefCoord(baseInterpolation=TRIM(names(ii)), &
                     baseContinuity="H1")
    ans = ans .AND. ALL(ABS(x(1:2, 1) - val) .LT. tol)
  END DO
END FUNCTION HasFirstNode

END PROGRAM main

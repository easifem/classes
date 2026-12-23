!----------------------------------------------------------------------------
!                                                            GetTimeWeights
!----------------------------------------------------------------------------

! Get the times at which SetByFunction evaluates the function, and the
! weights that turn these values into the time DOFs:
!
!   DOF(a) = sum_b weights(a, b) * f(sampleTimes(b))
!
! Lagrange basis (or no timefedof): the time DOFs are point values.
!   times present: sampleTimes = times, weights is the identity matrix
!   times absent:  sampleTimes = [0], all weights are 1
!
! Hierarchical basis: DOFs 1 and 2 are the values at the ends of the time
! element. The other DOFs are the L2 projection in time of the function
! minus its linear interpolation between the two ends.
!   times present: sampleTimes = [t1, t2, quadrature points in time]
!   times absent:  sampleTimes = [0], weights are 1 for DOFs 1 and 2, and
!                  0 for the others

SUBROUTINE GetTimeWeights(timefedof, timeCompo, sampleTimes, weights, times)
  USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
  USE BaseType, ONLY: ElemShapeData_
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: QuadraturePoint_
  USE Display_Method, ONLY: ToString
  USE ElemShapeData_Method, ONLY: ElemShapeDataDeallocate => DEALLOCATE
  USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
  USE QuadraturePoint_Method, ONLY: QuadraturePointDeallocate => DEALLOCATE
  USE ReallocateUtility, ONLY: Reallocate
  CLASS(TimeFEDOF_), POINTER, INTENT(IN) :: timefedof
  !! time FEDOF of the field, it can be null
  INTEGER(I4B), INTENT(IN) :: timeCompo
  !! number of time DOFs
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: sampleTimes(:)
  !! times at which the function is evaluated
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: weights(:, :)
  !! number of rows is timeCompo, number of columns is SIZE(sampleTimes)
  REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
  !! Lagrange: interpolation point of each time DOF
  !! hierarchical: start and end of the time element

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetTimeWeights()"
#endif
  INTEGER(I4B), PARAMETER :: tVertices = 2
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(ElemShapeData_) :: elemsd, geoElemsd
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP), ALLOCATABLE :: massMat(:, :), funcValue(:)
  INTEGER(I4B), ALLOCATABLE :: ipiv(:)
  INTEGER(I4B) :: ii, nips, tsize
  LOGICAL(LGT) :: isHierarchical, isTimes
#ifdef DEBUG_VER
  LOGICAL(LGT) :: isok
#endif

  isTimes = PRESENT(times)
  isHierarchical = .FALSE.
  IF (ASSOCIATED(timefedof)) THEN
    SELECT CASE (timefedof%GetBaseInterpolation())
    CASE ("HIER", "HEIR")
      isHierarchical = .TRUE.
    CASE DEFAULT
      isHierarchical = .FALSE.
    END SELECT

#ifdef DEBUG_VER
    isok = isHierarchical .OR. timefedof%IsLagrange()
    CALL AssertError1(isok, myName, &
                      "Only Lagrange and hierarchical interpolation in "// &
                      "time are supported; timefedof baseInterpolation "// &
                      "is "//timefedof%GetBaseInterpolation())
#endif
  END IF

#ifdef DEBUG_VER
  IF (isTimes) THEN
    tsize = timeCompo
    IF (isHierarchical) tsize = tVertices
    isok = SIZE(times) .EQ. tsize
    CALL AssertError1(isok, myName, &
                      "Size of times should be "//ToString(tsize))

    DO ii = 1, SIZE(times) - 1
      isok = ALL(ABS(times(ii + 1:) - times(ii)) .GT. math%zero)
      CALL AssertError1(isok, myName, &
                        "times should be distinct; times("// &
                        ToString(ii)//") is repeated.")
    END DO
  END IF
#endif

  IF (.NOT. isTimes) THEN
    CALL Reallocate(sampleTimes, 1)
    CALL Reallocate(weights, timeCompo, 1)
    sampleTimes = math%zero
    weights = math%one
    IF (isHierarchical) weights(tVertices + 1:, 1) = math%zero
    RETURN
  END IF

  IF (.NOT. isHierarchical) THEN
    CALL Reallocate(sampleTimes, timeCompo)
    CALL Reallocate(weights, timeCompo, timeCompo)
    sampleTimes = times(1:timeCompo)
    weights = math%zero
    DO ii = 1, timeCompo
      weights(ii, ii) = math%one
    END DO
    RETURN
  END IF

  ! hierarchical basis: order 1 has no DOFs other than the two ends
  nips = 0
  IF (timeCompo .GT. tVertices) THEN
    CALL timefedof%SetFE()
    fe => timefedof%GetFEPointer()
    CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                       geoElemsd=geoElemsd, quad=quad)
    nips = elemsd%nips
  END IF

  CALL Reallocate(sampleTimes, tVertices + nips)
  CALL Reallocate(weights, timeCompo, tVertices + nips)
  sampleTimes(1:tVertices) = times(1:tVertices)
  weights = math%zero
  DO ii = 1, tVertices
    weights(ii, ii) = math%one
  END DO

  IF (nips .EQ. 0) RETURN

  sampleTimes(tVertices + 1:) = elemsd%coord(1, 1:nips)

  CALL Reallocate(massMat, timeCompo, timeCompo)
  CALL Reallocate(ipiv, timeCompo)
  CALL Reallocate(funcValue, nips)

  ! Column ii: projection of the values at the quadrature points when f is
  ! 1 at sampleTimes(ii) and 0 at the other sample times
  DO ii = 1, tVertices + nips
    IF (ii .LE. tVertices) THEN
      funcValue(1:nips) = -elemsd%N(ii, 1:nips)
    ELSE
      funcValue = math%zero
      funcValue(ii - tVertices) = math%one
    END IF

    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, func=funcValue, ans=weights(tVertices + 1:, ii), &
      tsize=tsize, massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
      tVertices=tVertices)
  END DO

  DEALLOCATE (massMat, ipiv, funcValue)
  CALL ElemShapeDataDeallocate(elemsd)
  CALL ElemShapeDataDeallocate(geoElemsd)
  CALL QuadraturePointDeallocate(quad)
  fe => NULL()
END SUBROUTINE GetTimeWeights

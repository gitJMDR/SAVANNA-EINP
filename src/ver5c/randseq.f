      function randseq(is,pseed,old)
c use to preserve distinct random mumber sequence
      common/idum1/idum
      include 'pathname.inc'
      integer pseed(10),old(10)
      integer*8 ix8

c is=0 this is not an initializing call
c is>1 initialize the sequence with the seed passed in -same number every run
c is=1 initialize the sequence with a seed based on system time
c
      if(is.eq.0)then

        call random_seed(put=pseed(1:k))
        call random_number(x)
        call random_seed(get=old(1:k))

      else if(is.eq.1)then

        call random_seed
        call random_seed(size=k)
        call random_number(x)
        old=0.
        call random_seed(get=old(1:k))

        open(2,file=adjustl(outpath//'randseed.out'))
        write(2,*)k
        write(2,*)(old(i),i=1,k)
        write(2,*)'Size of random seed array (k) is on line 1'
        write(2,*)'Seed array values are on subsequent lines'
        write(2,*)'First random number = ',x
        close(2)


      else if(is.gt.1)then

        call random_seed(size=k)
c MBC2026 A-RW (notes/136): fill all k elements of the seed array from is. Was
c pseed(1)=is and the rest 0: with gfortran's generator (k=8) the first two draws
c were then the same for every seed, so every seed began random weather on the
c same source year. Element i is the i-th value of the minimal-standard generator
c x=mod(48271*x,2147483647) started from x=is, in 8-byte integers so 48271*x
c cannot overflow; every value is below 2**31-1 and fits pseed. Same is, same array.
        pseed=0
        old=0
        ix8=is
        do i=1,k
          ix8=mod(48271_8*ix8,2147483647_8)
          pseed(i)=int(ix8)
        end do
        call random_seed(put=pseed(1:k))
        call random_number(x)
        old=0.
        call random_seed(get=old(1:k))
c MBC2026 A-RW review (notes/136): a deliberate holding measure. old, the weather
c stream's saved state handed to ranweath, comes from the full seed array above.
c The generator itself is then put back in the state head's code left it in
c (pseed(1)=is, the rest 0, one draw), because fuelmoist.f:157 (ifiremod=4) draws
c from whatever state this leaves, and Jonathan decided (2026-11-18) that this
c ticket must not move recorded-weather runs. A separately seeded stream for fuel
c moisture is a later fire-phase ticket. Callers use only old (Init.f:282-283,
c Mainprog.f:174-175); the value returned is head's, as before.
        pseed=0
        pseed(1)=is
        call random_seed(put=pseed(1:k))
        call random_number(x)


      else if(is.lt.0)then

        open(2,file=adjustl(outpath//'randseed.out'))
        read(2,*)k
        read(2,*)(pseed(i),i=1,k)
        close(2)

        call random_seed(put=pseed(1:k))
        call random_number(x)
        open(2,file=outpath//'randval.out')
        write(2,*)'Starting random number generator from values on',
     -     ' randseed.out'
        write(*,*)'Starting random number generator from'
     -   //' values on randseed.out - see randval.out'
        write(2,*)'First random number = ',x
        close(2)
      end if

      randseq=x

      return
      end

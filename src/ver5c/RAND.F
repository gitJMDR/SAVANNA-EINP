      function rand(is)
      common/idum1/idum
      include 'pathname.inc'
      integer pseed(10),old(10)


c is=0 this is not an initializing call
c is>1 initialize the sequence with the seed passed in -same number every run
c is=1 initialize the sequence with a seed based on system time
c
      if(is.eq.0)then

        call random_number(x)

      else if(is.eq.1)then

        call random_seed
        call random_seed(size=k)
        call random_seed(get=old(1:k))
        call random_number(x)

        open(2,file=adjustl(outpath//'randseed.out'))
        write(2,*)k
        write(2,*)(old(i),i=1,k)
        write(2,*)'Size of random seed array (k) is on line 1'
        write(2,*)'Seed array values are on subsequent lines'
        write(2,*)'First random number = ',x
        close(2)

      else if(is.gt.1)then

        call random_seed
        call random_seed(size=k)
        pseed(1)=is
        do i=2,k
          pseed(i)=0
        end do
        call random_seed(put=pseed(1:k))
        call random_number(x)

      else if(is.lt.0)then

        open(2,file=outpath//'randseed.out')
        read(2,*)k
        read(2,*)(pseed(i),i=1,k)
        close(2)

        call random_seed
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

      rand=x
 

      return
      end

       subroutine sortord(n,data,order)
c simple exchange sort, puts an array in descending order
c and also returns an array of the indices of the orginal array
c after sorting

c to put in ascending order, change the lt to gt

       dimension data(n),order(n)

c order() is assumed to have values such as the following
c       do i=1,n
c        order(i)=i
c       end do

       do i=1,n-1
         do j=i+1,n
           if(data(i).lt.data(j))then

             temp=data(i)
             data(i)=data(j)
             data(j)=temp

             temp=order(i)
             order(i)=order(j)
             order(j)=temp
             
           end if
         end do
       end do

       return
       end



        function IsNan(x)
                logical IsNan
                real x,xx
                
                xx=huge(x)
                if(abs(x).gt.xx)then
                        IsNan=.True.
c                       write(*,*)IsNan,'x is NaN in func '
                else
                    IsNan=.False.
c                       write(*,*)IsNan,'x is OK in func '
                end if
                
                return
                end
                
   
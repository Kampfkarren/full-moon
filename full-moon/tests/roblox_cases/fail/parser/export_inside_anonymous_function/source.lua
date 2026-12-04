local f = function()
	export local insideAnonymous = 1
end
call(function()
	export const insideCallback = 1
end)

local function test()
	export local insideFunction = 1
end
function test2()
	@native export function insideFunction2() end
end

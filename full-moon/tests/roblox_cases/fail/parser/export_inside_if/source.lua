if true then
	export local insideIf = 1
elseif false then
	export function insideElseIf() end
else
	export local insideElse = 1
end

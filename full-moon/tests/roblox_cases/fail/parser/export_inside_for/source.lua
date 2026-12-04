for i = 1, 1 do
	export local insideFor = i
end
for _, v in pairs({}) do
	export const insideGenericFor = v
end

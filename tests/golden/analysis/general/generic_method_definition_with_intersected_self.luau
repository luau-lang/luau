type Object = any

export type Op = "Add" | "Multiply" | "Square" | "Divide" | "Custom" | "Subtract" | ""

export type Tracker<V = any> = {
	Id: string,

	Owner: any,
	Base: V,
	Current: V,
	Store: {}?,
	Replicate: boolean?,
	ExtraStores: { { Store: { [string]: any }, Key: string } },
	Loaded: { [string | EffectSpec]: Effect<any> },
	ByPriority: { [number]: { [string]: Effect<any> } },
	SpecData: { [string]: { [string]: any } },
	bindings: { [Object]: string },

	new: <_>(
		id: string,
		initial: V,
		effects: { string },
		owner: any,
		store: {}?
	) -> Tracker<V>,
	Destroy: (self: Tracker<V>) -> (),

	Get: (self: Tracker<V>, raw: boolean?) -> V,
	Update: (self: Tracker<V>, newValue: V) -> V,

	SetStore: (self: Tracker<V>, store: { [string]: any }) -> (),
	AddStore: (self: Tracker<V>, store: { [string]: any }, key: string?) -> (),
	AddEffect: (self: Tracker<V>, spec: string | EffectSpec) -> Effect,
	RemoveEffect: (self: Tracker<V>, spec: string | EffectSpec) -> (),
	Bind: (self: Tracker<V>, target: Object?, property: string) -> (),

	_process: (self: Tracker<V>) -> (),
}

export type EffectSpec = {
	Name: string,
	Handlers: { [string]: <self, value>(self: any, value: value) -> (value, boolean) }?,
	NumericHandler: (<self, value>(self: any, value: value) -> (value, boolean))?,
	NumericOp: Op?,
	Dependents: { [string]: { Update: (self: any) -> any } }?,
	Priority: number?,
	Initial: any?,
	Base: any?,
	Data: { [string]: any }?,
}

export type TimedEffect<V = any> = Effect<V> & {
	Duration: number,
	OnEnd: (self: TimedEffect<V>) -> (),
	Targets: { Tracker },
	Stackable: boolean?,
	Stack: number,
}

export type Effect<V = any> = {
	Base: V,
	Priority: number?,
	Name: string,

	Spec: EffectSpec,
	NumericOp: Op,
	Dependents: { [string]: { Update: (self: any) -> any } }?,
	Handlers: { [string]: <self, value>(self: Effect<V>, value: value) -> (value, boolean) }?,
	Update: (self: Effect<V>, newValue: V) -> (),
	Data: { [string]: any }?,

	new: (
		spec: string | EffectSpec,
		initial: V,
		params: {}?,
		owner: any
	) -> Effect<V>,
	Destroy: (self: Effect<V>) -> (),

	InitDependents: (self: Effect<V>) -> (),
	Apply: <_, value>(
		self: any,
		value: value,
		how: Op | { [string]: any }
	) -> value,
}

export type Registry<self> = {
	Move: (self: self) -> (),

	CreateTracker: <baseSelf, V>(
		self: Registry<self> & baseSelf,
		id: string,
		initial: V,
		effects: { string }?,
		holder: { [string]: Tracker }?,
		store: {}?
	) -> Tracker<V>,

	CreateEffect: <baseSelf, _, V>(
		self: Registry<self> & baseSelf,
		spec: string | EffectSpec,
		initial: V?,
		data: { [string]: any }?
	) -> Effect<V>,

	CreateTrackers: <baseSelf>(
		self: Registry<self> & baseSelf,
		values: { [string]: any },
		container: { [string]: Tracker }?,
		nested: boolean?
	) -> { Tracker },
	GetTracker: <baseSelf>(self: Registry<self> & baseSelf, name: string) -> Tracker?,
	GetEffect: <baseSelf>(self: Registry<self> & baseSelf, name: string) -> Effect?,
	AddEffectToTracker: <baseSelf>(
		self: Registry<self> & baseSelf,
		trackerName: string,
		spec: string | EffectSpec
	) -> (Tracker?, Effect?),

	UpdateTracker: <_, newValue>(
		self: Registry<self>,
		name: string,
		newValue: newValue
	) -> Tracker<newValue>?,
	UpdateEffect: <_, newValue>(
		self: Registry<self>,
		name: string,
		newValue: newValue
	) -> Effect<newValue>,

	Trackers: { [string]: Tracker | { Tracker } },
	Effects: { [string]: Effect },
}

local Registry: Registry<any> = {} :: any
local Effect = {} :: any
function Registry.CreateEffect<self, _, V>(
	self: Registry<self> & self,
	spec: string | EffectSpec,
	initial: V?,
	data: { [string]: any }?
): Effect<V>
	local effect = Effect.new(spec, initial, data, self)

	self.Effects[effect.Name] = effect

	return effect
end

return Registry

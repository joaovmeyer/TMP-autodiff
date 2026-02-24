#include <cmath>
#include <tuple>
#include <unordered_map>
#include <typeindex>
#include <iostream>
#include <array>
#include <string_view>



template <typename ID>
struct Var;

template <typename ID, typename... Ts>
constexpr float get_val(Var<ID> v, Ts&&...) {
	return v.val;
}

template <typename ID, typename T, typename... Ts>
constexpr float get_val(T&&, Ts&&... rest) {
	return get_val<ID>(std::forward<Ts>(rest)...);
}



template <typename ID>
struct Var {

	float val{};

	constexpr Var() {}
	explicit constexpr Var(float v) : val(v) {}
	constexpr void operator = (float v) { val = v; }

	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return get_val<ID>(std::forward<Args>(args)...);
	}
};


// using a lambda there will give me a new type every time the macro is expanded
#define make_var(x) Var<decltype([]{})>{x}


template <typename T, std::size_t... Is>
constexpr auto make_many_vars(std::index_sequence<Is...>) {
	return std::make_tuple(Var<decltype([]{})>{static_cast<float>(Is) * 0.0f}...);
}

// this gives me a new make_many_vars each time the macro is expanded
#define make_vars(N) make_many_vars<decltype([]{})>(std::make_index_sequence<N>{})





// array version
template <typename T, std::size_t... Is>
constexpr auto make_vars_from_array(const auto& arr, std::index_sequence<Is...>) {
	return std::make_tuple(Var<decltype([]{})>{arr[Is]}...);
}



#define vars_from_array(N) make_vars_from_array<decltype([]{})>(N, std::make_index_sequence<N.size()>())









template <float V>
struct Const {
	[[nodiscard]] static constexpr float eval(auto&&...) { return V; }
};

template <float V>
constexpr auto make_const() {
	return Const<V>{};
}



template <typename L, typename R>
struct Add {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return L::eval(std::forward<Args>(args)...) + R::eval(std::forward<Args>(args)...);
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename L, typename R>
struct Mul {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return L::eval(std::forward<Args>(args)...) * R::eval(std::forward<Args>(args)...);
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename E>
struct Neg {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return -E::eval(std::forward<Args>(args)...);
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename E>
struct Sin {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return std::sin(E::eval(std::forward<Args>(args)...));
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename E>
struct Cos {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return std::cos(E::eval(std::forward<Args>(args)...));
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename E>
struct Exp {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return std::exp(E::eval(std::forward<Args>(args)...));
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename L, typename R>
struct Div {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return L::eval(std::forward<Args>(args)...) / R::eval(std::forward<Args>(args)...);
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};

template <typename E>
struct Log {
	template <typename... Args>
	[[nodiscard]] static constexpr float eval(Args&&... args) {
		return std::log(E::eval(std::forward<Args>(args)...));
	}
	template <typename... Args> constexpr float operator()(Args&&... args) const { return eval(std::forward<Args>(args)...); }
};



template <typename A, typename B>
using Sub = Add<A, Neg<B>>;





// takes f(var, ...) and turns it into f(new_var, ...)
// maybe I should do it with structs and using type = ... inside them? Maybe...
template<template<typename...> typename E, typename... Children, typename Var, typename NewVar>
constexpr auto substitute(E<Children...> expr, Var var, NewVar new_var) {
	if constexpr (std::is_same_v<E<Children...>, Var>) {
		return new_var;
	} else {
		return E<decltype(substitute(Children{}, var, new_var))...>{};
	}
}

template<typename Expr, typename Var, typename NewVar>
requires(!std::is_same_v<Expr, Var>)
constexpr auto substitute(Expr expr, Var, NewVar) {
	return expr;
}







template <typename E, typename WRT>
struct Derivative;

template <typename ID1, typename ID2>
struct Derivative<Var<ID1>, Var<ID2>> {
	using type = Const<std::is_same_v<ID1, ID2> ? 1.0f : 0.0f>;
};

template <float V, typename WRT>
struct Derivative<Const<V>, WRT> {
	using type = Const<0.0f>;
};

template <typename L, typename R, typename WRT>
struct Derivative<Add<L, R>, WRT> {
	using type = Add<typename Derivative<L, WRT>::type, typename Derivative<R, WRT>::type>;
};

template <typename L, typename R, typename WRT>
struct Derivative<Mul<L, R>, WRT> {
	using type = Add<Mul<typename Derivative<L, WRT>::type, R>, Mul<L, typename Derivative<R, WRT>::type>>;
};

template <typename E, typename WRT>
struct Derivative<Neg<E>, WRT> {
	using type = Neg<typename Derivative<E, WRT>::type>;
};

template <typename E, typename WRT>
struct Derivative<Sin<E>, WRT> {
	using type = Mul<Cos<E>, typename Derivative<E, WRT>::type>;
};

template <typename E, typename WRT>
struct Derivative<Cos<E>, WRT> {
	using type = Neg<Mul<Sin<E>, typename Derivative<E, WRT>::type>>;
};

template <typename E, typename WRT>
struct Derivative<Exp<E>, WRT> {
	using type = Mul<Exp<E>, typename Derivative<E, WRT>::type>;
};

template <typename L, typename R, typename WRT>
struct Derivative<Div<L, R>, WRT> {
	using dL = typename Derivative<L, WRT>::type;
	using dR = typename Derivative<R, WRT>::type;
	using type = Div<Sub<Mul<dL, R>, Mul<L, dR>>, Mul<R, R>>;
};

template <typename E, typename WRT>
struct Derivative<Log<E>, WRT> {
	using type = Div<typename Derivative<E, WRT>::type, E>;
};



template <typename E, typename WRT>
constexpr auto make_derivative_function(E&& e, WRT&& wrt) {
	using derivative = Derivative<std::remove_cvref_t<E>, std::remove_cvref_t<WRT>>::type;
	return derivative{};
}




constexpr auto operator + (auto&& e1, auto&& e2) {
	return Add<std::remove_cvref_t<decltype(e1)>, std::remove_cvref_t<decltype(e2)>>{};
}

constexpr auto operator - (auto&& e1, auto&& e2) {
	return Sub<std::remove_cvref_t<decltype(e1)>, std::remove_cvref_t<decltype(e2)>>{};
}

constexpr auto operator * (auto&& e1, auto&& e2) {
	return Mul<std::remove_cvref_t<decltype(e1)>, std::remove_cvref_t<decltype(e2)>>{};
}

constexpr auto operator / (auto&& e1, auto&& e2) {
	return Div<std::remove_cvref_t<decltype(e1)>, std::remove_cvref_t<decltype(e2)>>{};
}

constexpr auto log(auto&& e) {
	return Log<std::remove_cvref_t<decltype(e)>>{};
}

constexpr auto sin(auto&& e) {
	return Sin<std::remove_cvref_t<decltype(e)>>{};
}

constexpr auto cos(auto&& e) {
	return Cos<std::remove_cvref_t<decltype(e)>>{};
}





template <typename Expr, typename... Vars>
struct Gradient {
	template <typename... Args>
	constexpr auto operator () (Args&&... args) const {
		return std::make_tuple(Derivative<Expr, Vars>::type::eval(std::forward<Args>(args)...)...);
	}
};

template <typename Expr, typename... Vars>
constexpr auto make_gradient(Expr&& e, const std::tuple<Vars...>& vars) {
	return Gradient<std::remove_cvref_t<Expr>, std::remove_cvref_t<Vars>...>{};
}







template <typename... Vars>
constexpr auto gradient_descent(std::tuple<Vars...> vars, auto gradient_func, int iter, float lr) {

	auto step_vars = [&]<std::size_t... Is>(auto&& grad, std::index_sequence<Is...>) {
		((std::get<Is>(vars).val -= std::get<Is>(grad) * lr), ...);
	};
	
	constexpr auto indices = std::make_index_sequence<sizeof...(Vars)>{};
	for (int i = 0; i < iter; ++i) {
		step_vars(std::apply(gradient_func, vars), indices);
	}

	return vars;
}


constexpr auto gradient_descent(auto x, auto derivative_func, int iter, float lr) {
	for (int i = 0; i < iter; ++i) {
		float der = derivative_func(x);
		x = x.val - der * lr;
	}

	return x;
}



template <typename Tup>
constexpr auto Griewank(Tup&& tup, auto&& func) {
	constexpr std::size_t N = std::tuple_size_v<std::remove_reference_t<Tup>>;
	
	auto sum_vars = []<typename... Vs>(Vs&&... vars) { return (... + (vars * vars)); };
	auto prod_vars = [&]<std::size_t... Is>(std::index_sequence<Is...>) {
		return (... * (func.template operator()<Is>(std::get<Is>(tup))));
	}(std::make_index_sequence<N>{});

	return Const<1.0f>{} + Const<1.0f / 4000.0f>{} * std::apply(sum_vars, tup) - prod_vars;
}



template <typename... Args>
void print(Args&&... args) {
	using namespace std::literals::string_view_literals;
	std::string_view sep{};
	((std::cout << sep << std::forward<Args>(args), sep = ", "sv), ...);
	std::cout << "\n";
}



constexpr std::size_t factorial(std::size_t n) {
	return n == 0 ? 1 : n * factorial(n - 1);
}

template <std::size_t N>
constexpr auto pow(auto f) {
	if constexpr (N == 0) return Const<1.0f>{};
	else return f * pow<N - 1>(f);
}

template <std::size_t K>
constexpr auto make_derivatives(auto f, auto x) {
	if constexpr (K == 0) {
		return std::tuple{f};
	} else {
		auto prev = make_derivatives<K - 1>(f, x);
		auto last = std::get<K - 1>(prev);
		auto next = make_derivative_function(last, x);
		return std::tuple_cat(prev, std::tuple{next});
	}
}

template <std::size_t K>
constexpr auto householder_iteration(auto f, auto x) {
	auto derivs = make_derivatives<K>(f, x);

	auto f1 = std::get<1>(derivs);
	auto u = std::get<0>(derivs) / f1;

	if constexpr (K == 1) {
		auto step = x - u;
		return [=](auto xk) { return step(xk); };
	} else {

		auto S = Const<1.0f>{} + [&]<std::size_t... Is>(std::index_sequence<Is...>) {
			return (... + (pow<Is + 1>(u) * std::get<Is + 2>(derivs) / (Const<static_cast<float>(factorial(Is + 2))>{} * f1)));
		}(std::make_index_sequence<K - 1>{});

		auto step = x - u / S;

		return [=](auto xk) {
			return step(xk);
		};
	}
}


template <std::size_t N>
constexpr auto Taylor_approx(auto f, auto x, auto a) {

	auto fa = substitute(f, x, a);

	// first N-order derivative of f WRT x
	auto derivs = make_derivatives<N>(fa, a);

	auto approx = [&]<std::size_t... Is>(std::index_sequence<Is...>) {
		return (... + (std::get<Is>(derivs) / Const<static_cast<float>(factorial(Is))>{} * pow<Is>(x - a)));
	}(std::make_index_sequence<N>{});

	return approx;
}



int main() {

	auto x = make_var(0.0f);
	auto f = Const<-1.0f>{} + Const<10.0f>{} * x + Const<6.0f>{} * x * x + x * x * x;
	auto step_func = householder_iteration<2>(f, x);

	auto x1_val = step_func(x); x.val = x1_val;
	auto x2_val = step_func(x); x.val = x2_val;
	auto x3_val = step_func(x); x.val = x3_val;

	print(0.0f, x1_val, x2_val, x3_val);

	return 0;
}

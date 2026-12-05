package main

import (
	"bytes"
	"strconv"
	"strings"
)

type Microwave struct {
	display int
}

func (m *Microwave) Append(digit int) {
	val := m.display
	if val != 0 {
		val *= 10
	}
	val += digit
	if val < 10000 {
		m.display = val
	}
}

func (m *Microwave) Multiply(digit int) {
	val := m.display * digit
	if val < 10000 {
		m.display = val
	}
}

func (m *Microwave) Divide(digit int) {
	m.display /= digit
}

func (m *Microwave) Replace(old, new int) {
	s := strconv.Itoa(m.display)
	s = strings.ReplaceAll(s, strconv.Itoa(old), strconv.Itoa(new))
	val, err := strconv.Atoi(s)
	if err != nil {
		panic(err)
	}
	m.display = val
}

func (m *Microwave) Oct() {
	oct := strconv.FormatInt(int64(m.display), 8)
	val, err := strconv.Atoi(oct)
	if err != nil {
		panic(err)
	}
	if val < 10000 {
		m.display = val
	}
}

func (m *Microwave) Bksp() {
	m.display /= 10
}

func (m *Microwave) Press(input []byte) {
	input = bytes.Trim(input, "[]")
	buttons := bytes.SplitSeq(input, []byte("]["))
	for button := range buttons {
		Parse(button)(m)
	}
}

func Parse(button []byte) func(m *Microwave) {
	button = bytes.Trim(button, "[]")
	a, b, ok := bytes.Cut(button, []byte("->"))
	if ok {
		ai, err := strconv.Atoi(string(a))
		if err != nil {
			panic(err)
		}
		bi, err := strconv.Atoi(string(b))
		if err != nil {
			panic(err)
		}
		return func(m *Microwave) { m.Replace(ai, bi) }
	}
	switch button[0] {
	case '*':
		a, err := strconv.Atoi(string(button[1:]))
		if err != nil {
			panic(err)
		}
		return func(m *Microwave) { m.Multiply(a) }
	case '/':
		a, err := strconv.Atoi(string(button[1:]))
		if err != nil {
			panic(err)
		}
		return func(m *Microwave) { m.Divide(a) }
	case 'o':
		return func(m *Microwave) { m.Oct() }
	case 'b':
		return func(m *Microwave) { m.Bksp() }
	default:
		a, err := strconv.Atoi(string(button))
		if err != nil {
			panic(err)
		}
		return func(m *Microwave) { m.Append(a) }
	}
}

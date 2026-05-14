#pragma once
#include <string>
#include <sstream>
#include <iomanip>
#include <stdexcept>
#include <cmath>
#include <vector>
#include <algorithm>
#include <sstream>
#include <map>

class Measurement
{

private:
    double measurement_value;
    double meas_uncert;
    std::string unit;

public:
    Measurement(double measurement_value, double meas_uncert, std::string unit) : measurement_value(measurement_value), meas_uncert(meas_uncert), unit(unit) {};

    std::vector<std::string> Unit_converter(std::string unit, std::string other_unit)
    {

        std::stringstream ss(unit);
        std::string word;

        std::vector<std::string> unit_vec;
        std::vector<std::string> other_unit_vec;

        std::map<std::string, int> unit_map;

        while (ss >> word)
        {
            unit_vec.push_back(word);
        }

        std::stringstream oss(other_unit);

        while (oss >> word)
        {
            other_unit_vec.push_back(word);
        }

        for (std::string value : unit_vec)
        {
            if (value.find("^") != std::string::npos)
            {
                int ar_pos = value.find("^");
                std::string modified_val = value.substr(0, ar_pos);
                int cur_pow = std::stoi(value.substr(ar_pos + 1));

                if (unit_map.find(modified_val) == unit_map.end())
                {

                    unit_map[modified_val] = cur_pow;
                }
                else
                {
                    unit_map[modified_val] += cur_pow;
                }
            }
            else
            {
                if (unit_map.find(value) == unit_map.end())
                {

                    unit_map[value] = 1;
                }
                else
                {
                    unit_map[value] += 1;
                }
            }
        }

        for (std::string value : other_unit_vec)
        {
            if (value.find("^") != std::string::npos)
            {
                int ar_pos = value.find("^");
                std::string modified_val = value.substr(0, ar_pos);
                int cur_pow = std::stoi(value.substr(ar_pos + 1));

                if (unit_map.find(modified_val) == unit_map.end())
                {

                    unit_map[modified_val] = cur_pow;
                }
                else
                {
                    unit_map[modified_val] += cur_pow;
                }
            }
            else
            {
                if (unit_map.find(value) == unit_map.end())
                {

                    unit_map[value] = 1;
                }
                else
                {
                    unit_map[value] += 1;
                }
            }
        }

        std::vector<std::string> final_units;
        for (const auto &valPair : unit_map)
        {
            const auto un = valPair.first;
            const auto power = valPair.second;

            if (power > 1 || power < 1)
            {
                std::string new_unit = un + "^" + std::to_string(power);
                final_units.push_back(new_unit);
            }
            else
            {
                final_units.push_back(un);
            }
        }
        return final_units;
    }

    std::string ToString()
    {
        std::ostringstream os;
        os << std::scientific << std::setprecision(2) << measurement_value;
        os << " +- ";
        os << std::scientific << std::setprecision(2) << meas_uncert << " ";

        if (!unit.empty())
        {
            os << unit << " "; // only add this when unit exists
        }
        return os.str();
    }

    Measurement Add(Measurement other_meas)
    {
        if (unit != other_meas.unit)
        {
            throw std::invalid_argument(" ");
        }

        double new_meas = measurement_value + other_meas.measurement_value;

        double new_uncert = std::sqrt(meas_uncert * meas_uncert + other_meas.meas_uncert * other_meas.meas_uncert);

        return Measurement(new_meas, new_uncert, unit);
    }

    Measurement Subtract(Measurement other_meas)
    {
        if (unit != other_meas.unit)
        {
            throw std::invalid_argument(" ");
        }

        double new_meas = measurement_value - other_meas.measurement_value;

        double new_uncert = std::sqrt(meas_uncert * meas_uncert + other_meas.meas_uncert * other_meas.meas_uncert);

        return Measurement(new_meas, new_uncert, unit);
    }
    Measurement Multiply(Measurement other)
    {

        double multiplied_meas = measurement_value * other.measurement_value;

        double multi_uncert = std::sqrt(pow((meas_uncert / measurement_value), 2) + pow((other.meas_uncert / other.measurement_value), 2));

        multi_uncert = std::abs(multiplied_meas) * multi_uncert;

        std::vector<std::string> unit_org = Unit_converter(unit, other.unit);
        std::sort(unit_org.begin(), unit_org.end());

        std::string multi_unit;

        for (size_t i = 0; i < unit_org.size(); ++i)
        {
            if (i > 0)
            {
                multi_unit += " "; // space *between* units
            }
            multi_unit += unit_org[i];
        }

        // need to modify strinsg to reflect multiplication
        //"m*m"= "m^2"
        // m*m^-1= m^-2
        //

        return Measurement(multiplied_meas, multi_uncert, multi_unit);
    }

    Measurement Divide(Measurement other)
    {
        // Step 1: Compute the divided value
        double divide_meas = measurement_value / other.measurement_value;

        // Step 2: Compute the new uncertainty (same formula you already had)
        double divide_uncert = std::sqrt(
            std::pow(meas_uncert / measurement_value, 2) +
            std::pow(other.meas_uncert / other.measurement_value, 2));
        divide_uncert = std::abs(divide_meas) * divide_uncert;

        // Step 3: Create a map to hold all base units and their exponents
        std::map<std::string, int> unit_map;

        // ---- helper function to process tokens like "m", "sec^3", "liter^-1" ----
        auto process_token_func = [](std::map<std::string, int> &mapRef,
                                     const std::string &token, int sign)
        {
            if (token.empty())
                return;

            size_t pos = token.find('^');
            std::string base;
            int exp;

            if (pos == std::string::npos)
            {
                base = token;
                exp = 1;
            }
            else
            {
                base = token.substr(0, pos);
                exp = std::stoi(token.substr(pos + 1)); // handles negatives too
            }

            // Update the exponent in the map.
            // sign = +1 for numerator (this->unit), -1 for denominator (other.unit)
            mapRef[base] += sign * exp;
        };

        // Step 4: Parse numerator units (this->unit)
        {
            std::stringstream ss(unit);
            std::string tok;
            while (ss >> tok)
            {
                process_token_func(unit_map, tok, +1); // add exponents
            }
        }

        // Step 5: Parse denominator units (other.unit)
        {
            std::stringstream ss(other.unit);
            std::string tok;
            while (ss >> tok)
            {
                process_token_func(unit_map, tok, -1); // subtract exponents
            }
        }

        // Step 6: Build a clean, sorted string from the unit map
        std::vector<std::string> unit_org;
        for (const auto &p : unit_map)
        {
            const std::string &base = p.first;
            int power = p.second;

            if (power == 0)
                continue; // canceled out (like m/m)
            if (power == 1)
                unit_org.push_back(base);
            else
                unit_org.push_back(base + "^" + std::to_string(power));
        }

        std::sort(unit_org.begin(), unit_org.end());

        std::string divide_unit;
        for (size_t i = 0; i < unit_org.size(); ++i)
        {
            if (i > 0)
                divide_unit += " ";
            divide_unit += unit_org[i];
        }

        // Step 7: Return the new Measurement
        return Measurement(divide_meas, divide_uncert, divide_unit);
    }

    Measurement RaisedToPower(int power)
    {

        double power_meas = pow(measurement_value, power);

        double pow_uncert = std::abs(power * (pow(measurement_value, power - 1)) * meas_uncert);

        std::string pow_unit = unit + "^" + std::to_string(power);

        if (power == 0)
        {
            pow_unit = "";
        }
        if (power == 1)
        {
            pow_unit = unit;
        }

        return Measurement(power_meas, pow_uncert, pow_unit);
    }
};

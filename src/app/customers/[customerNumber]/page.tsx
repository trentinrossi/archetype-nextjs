'use client';

import React, { useEffect, useState } from 'react';
import { useParams, useRouter } from 'next/navigation';
import { customerService } from '@/services/customerService';
import { Customer } from '@/types/customer';
import { Button, Input } from '@/components/ui';

export default function CustomerDetailPage() {
  const params = useParams();
  const router = useRouter();
  const [customer, setCustomer] = useState<Customer | null>(null);
  const [loading, setLoading] = useState(false);
  const [error, setError] = useState<string | null>(null);
  const [searchNumber, setSearchNumber] = useState('');
  const [isSearchMode, setIsSearchMode] = useState(true);

  useEffect(() => {
    if (params.customerNumber && params.customerNumber !== 'search') {
      setSearchNumber(params.customerNumber as string);
      fetchCustomer(params.customerNumber as string);
    }
  }, [params.customerNumber]);

  const fetchCustomer = async (customerNumber: string) => {
    try {
      setLoading(true);
      setError(null);
      const data = await customerService.getCustomerByNumber(customerNumber);
      setCustomer(data);
      setIsSearchMode(false);
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to load customer');
      setCustomer(null);
      console.error(err);
    } finally {
      setLoading(false);
    }
  };

  const handleSearch = (e: React.FormEvent) => {
    e.preventDefault();
    
    if (!searchNumber.trim()) {
      setError('Please enter a customer number');
      return;
    }

    if (!customerService.validateCustomerNumber(searchNumber)) {
      setError('CUSTOMER NUMBER IS INVALID - Must be exactly 6 numeric characters');
      return;
    }

    fetchCustomer(searchNumber);
  };

  const handleDelete = async () => {
    if (!customer) return;
    if (!confirm('Are you sure you want to delete this customer?')) return;
    
    try {
      await customerService.deleteCustomer(customer.customerNumber);
      router.push('/customers');
    } catch (err) {
      alert(err instanceof Error ? err.message : 'Failed to delete customer');
      console.error(err);
    }
  };

  const handleNewSearch = () => {
    setCustomer(null);
    setSearchNumber('');
    setError(null);
    setIsSearchMode(true);
  };

  return (
    <div className="p-6 max-w-4xl mx-auto">
      <div className="flex justify-between items-center mb-6">
        <h1 className="text-2xl font-bold">Customer Inquiry</h1>
        <Button variant="secondary" onClick={() => router.push('/customers')}>
          Back to List
        </Button>
      </div>

      <div className="bg-white shadow rounded-lg p-6 mb-6">
        <h2 className="text-lg font-semibold mb-4">Customer Search</h2>
        <form onSubmit={handleSearch} className="flex gap-4">
          <div className="flex-1">
            <Input
              label="Customer Number"
              value={searchNumber}
              onChange={(e) => {
                setSearchNumber(e.target.value);
                setError(null);
              }}
              placeholder="Enter 6-digit customer number"
              maxLength={6}
              required
            />
          </div>
          <div className="flex items-end gap-2">
            <Button type="submit" disabled={loading}>
              {loading ? 'Searching...' : 'Retrieve Customer'}
            </Button>
            {customer && (
              <Button type="button" variant="secondary" onClick={handleNewSearch}>
                New Search
              </Button>
            )}
          </div>
        </form>
        {error && (
          <div className="mt-4 p-3 bg-red-50 border border-red-200 rounded text-red-700">
            {error}
          </div>
        )}
      </div>

      {customer && (
        <div className="bg-white shadow rounded-lg p-6">
          <div className="flex justify-between items-center mb-6">
            <h2 className="text-lg font-semibold">Customer Details</h2>
            <div className="flex gap-2">
              <Button onClick={() => router.push(`/customers/${customer.customerNumber}/edit`)}>
                Update
              </Button>
              <Button variant="danger" onClick={handleDelete}>
                Delete
              </Button>
            </div>
          </div>
          
          <div className="grid grid-cols-1 md:grid-cols-2 gap-6">
            <div>
              <label className="block text-sm font-semibold text-gray-700 mb-1">
                Customer Number
              </label>
              <p className="text-gray-900 font-mono">{customer.customerNumber}</p>
            </div>
            
            <div>
              <label className="block text-sm font-semibold text-gray-700 mb-1">
                Customer Name
              </label>
              <p className="text-gray-900">{customer.customerName}</p>
            </div>
            
            <div className="md:col-span-2">
              <label className="block text-sm font-semibold text-gray-700 mb-1">
                Address
              </label>
              <p className="text-gray-900">{customer.customerAddress}</p>
            </div>
            
            <div>
              <label className="block text-sm font-semibold text-gray-700 mb-1">
                Phone Number
              </label>
              <p className="text-gray-900">{customer.customerPhone}</p>
            </div>
            
            <div>
              <label className="block text-sm font-semibold text-gray-700 mb-1">
                Credit Limit
              </label>
              <p className="text-gray-900 text-lg font-semibold text-green-600">
                ${customer.customerCreditLimit.toLocaleString('en-US', { minimumFractionDigits: 2, maximumFractionDigits: 2 })}
              </p>
            </div>
            
            {customer.customerAge && (
              <div>
                <label className="block text-sm font-semibold text-gray-700 mb-1">
                  Age
                </label>
                <p className="text-gray-900">{customer.customerAge} years</p>
              </div>
            )}
            
            {customer.annualIncome && (
              <div>
                <label className="block text-sm font-semibold text-gray-700 mb-1">
                  Annual Income
                </label>
                <p className="text-gray-900">
                  ${customer.annualIncome.toLocaleString('en-US', { minimumFractionDigits: 2, maximumFractionDigits: 2 })}
                </p>
              </div>
            )}
            
            {customer.creditScore && (
              <div>
                <label className="block text-sm font-semibold text-gray-700 mb-1">
                  Credit Score
                </label>
                <p className="text-gray-900">
                  <span className={`px-3 py-1 rounded text-sm font-semibold ${
                    customer.creditScore >= 740 ? 'bg-green-100 text-green-800' :
                    customer.creditScore >= 670 ? 'bg-blue-100 text-blue-800' :
                    customer.creditScore >= 580 ? 'bg-yellow-100 text-yellow-800' :
                    'bg-red-100 text-red-800'
                  }`}>
                    {customer.creditScore}
                    {customer.creditScore >= 800 ? ' (Excellent)' :
                     customer.creditScore >= 740 ? ' (Very Good)' :
                     customer.creditScore >= 670 ? ' (Good)' :
                     customer.creditScore >= 580 ? ' (Fair)' : ' (Poor)'}
                  </span>
                </p>
              </div>
            )}
            
            {customer.createdAt && (
              <div>
                <label className="block text-sm font-semibold text-gray-700 mb-1">
                  Created At
                </label>
                <p className="text-gray-900">
                  {new Date(customer.createdAt).toLocaleString()}
                </p>
              </div>
            )}
            
            {customer.updatedAt && (
              <div>
                <label className="block text-sm font-semibold text-gray-700 mb-1">
                  Last Updated
                </label>
                <p className="text-gray-900">
                  {new Date(customer.updatedAt).toLocaleString()}
                </p>
              </div>
            )}
          </div>
        </div>
      )}
    </div>
  );
}
